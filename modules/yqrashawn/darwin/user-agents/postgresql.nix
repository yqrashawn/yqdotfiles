{
  config,
  lib,
  pkgs,
  inputs,
  ...
}:

let
  homeDir = "/Users/${config.user.name}";
  # Old PG17 cluster: the pg_upgrade source, never written by a successful migration;
  # it is served again (and so written) only while migration keeps failing.
  oldDataDir = "${homeDir}/.local/share/postgresql";
  dataDir = "${homeDir}/.local/share/postgresql-18";
  upgradeWorkDir = "${homeDir}/.local/state/postgresql-upgrade";

  isAarch64 = pkgs.stdenv.hostPlatform.isAarch64;

  # PostgreSQL with pgvector + pg_search (pg_search only on aarch64).
  # pg_search requires Rust 1.90 toolchain via cargo-pgrx which has no
  # x86_64-darwin binary cache — impractical to build on Intel Macs.
  withExtensions = postgresql: postgresql.withPackages (ps:
    [ ps.pgvector ] ++ pkgs.lib.optionals isAarch64 [
      ((pkgs.callPackage "${inputs.paradedb-src}/nix/pg_search.nix" {
        cargo-pgrx = pkgs.cargo-pgrx_0_16_1;
        inherit postgresql;
      }).overrideAttrs (old: {
        meta = old.meta // { broken = false; };
        # zstd-sys and libgit2-sys need the system libs (nixpkgs sets *_NO_VENDOR) since the bump
        buildInputs = (old.buildInputs or [ ]) ++ [ pkgs.zstd pkgs.libgit2 ];
      }))
    ]
  );

  pg17 = withExtensions pkgs.postgresql_17;
  pg18 = withExtensions pkgs.postgresql_18;

  preload = pkgs.lib.optionalString isAarch64 "-c shared_preload_libraries=pg_search";

  # PG_* env vars only exist so the script can be tested against copies;
  # launchd never sets them, so the real paths below are used.
  startScript = pkgs.writeShellScript "postgresql-start" ''
    set -eu

    OLD=''${PG_OLD_DATA:-${oldDataDir}}
    NEW=''${PG_NEW_DATA:-${dataDir}}
    # The cluster is built in $TMP and renamed to $NEW only once complete, so
    # $NEW/PG_VERSION exists only for finished clusters even if this script is
    # SIGKILLed or the machine dies mid-migration (initdb writes PG_VERSION early).
    TMP="$NEW.tmp"
    WORK=''${PG_UPGRADE_WORKDIR:-${upgradeWorkDir}}
    export LC_ALL=''${LC_ALL:-en_US.UTF-8}

    log() { echo "postgresql-start: $*" >&2; }

    building=0
    cleanup() {
      rc=$?
      if [ "$building" = 1 ]; then
        log "FAILED (exit $rc): removing half-built $TMP so the next start retries; $OLD is untouched"
        /bin/rm -rf "$TMP"
      fi
      exit "$rc"
    }
    trap cleanup EXIT
    trap 'exit 143' TERM INT HUP

    if [ ! -f "$NEW/PG_VERSION" ]; then
      building=1
      # Leftovers from a previous attempt that died half-way (never renamed to $NEW).
      /bin/rm -rf "$TMP"

      if [ -f "$OLD/PG_VERSION" ]; then
        oldver=$(cat "$OLD/PG_VERSION")
        if [ "$oldver" != 17 ]; then
          log "$OLD is PG $oldver, only 17 -> 18 is supported; refusing to start an empty cluster"
          exit 1
        fi

        # pg_upgrade needs matching checksum setting; PG18 initdb enables them by default.
        controldata=$(${pg17}/bin/pg_controldata "$OLD")
        if echo "$controldata" | /usr/bin/grep -Eq 'checksum version: +0$'; then
          checksums=--no-data-checksums
        else
          checksums=--data-checksums
        fi

        log "migrating $OLD (PG 17) -> $NEW (PG 18, built in $TMP) with pg_upgrade (copy mode)"
        ${pg18}/bin/initdb -D "$TMP" -E UTF8 -U "$(id -un)" "$checksums"

        /bin/mkdir -p "$WORK"
        cd "$WORK"
        if ! ${pg18}/bin/pg_upgrade \
            -b ${pg17}/bin -B ${pg18}/bin \
            -d "$OLD" -D "$TMP" \
            -p 50417 -P 50418 \
            -s "''${PG_UPGRADE_SOCKETDIR:-$WORK}" \
            -o "${preload}" -O "${preload}"; then
          # PG 15+ writes its logs to <new datadir>/pg_upgrade_output.d, i.e. inside $TMP.
          failed="$WORK/failed-$(date -u +%Y%m%dT%H%M%SZ)"
          if [ -d "$TMP/pg_upgrade_output.d" ]; then
            /bin/mkdir -p "$failed"
            /bin/cp -R "$TMP/pg_upgrade_output.d/." "$failed/" || true
            log "pg_upgrade FAILED; logs kept in $failed (tail of each *.log below)"
            /usr/bin/find "$failed" -name '*.log' -exec /usr/bin/tail -n 40 {} + >&2 || true
          else
            log "pg_upgrade FAILED; it left no pg_upgrade_output.d in $TMP"
          fi
          /bin/rm -rf "$TMP"
          building=0
          # Never start a second server on a data dir that a live postmaster owns.
          oldpid=$(/usr/bin/head -n 1 "$OLD/postmaster.pid" 2>/dev/null || true)
          # A stale pid file can name an unrelated process after a reboot, so require a postgres one.
          if [ -n "$oldpid" ] && /bin/ps -p "$oldpid" -o comm= 2>/dev/null | /usr/bin/grep -q postgres; then
            log "old cluster $OLD is served by live postmaster pid $oldpid; not starting another, exiting 1"
            exit 1
          fi
          # Not a postgres process: the pid file is stale, and postgres would refuse to
          # start while its pid is held by some unrelated live process.
          [ -z "$oldpid" ] || /bin/rm -f "$OLD/postmaster.pid"
          log "RUNNING PG17 ON $OLD because migration to PG18 failed; the next agent start (reboot, re-login or darwin-rebuild switch) retries the migration"
          exec ${pg17}/bin/postgres -D "$OLD" ''${PG_PORT:+-p "$PG_PORT"} ''${PG_SOCKET_DIR:+-k "$PG_SOCKET_DIR"} ${preload}
        fi
        log "pg_upgrade succeeded"
      else
        log "no previous cluster, running plain initdb for $NEW (in $TMP)"
        ${pg18}/bin/initdb -D "$TMP" -E UTF8
      fi
      # $NEW has no PG_VERSION here, so it holds no finished cluster; mv into an
      # existing directory would nest $TMP inside it instead of replacing it.
      /bin/rm -rf "$NEW"
      /bin/mv "$TMP" "$NEW"
      building=0
    fi

    exec ${pg18}/bin/postgres -D "$NEW" ''${PG_PORT:+-p "$PG_PORT"} ''${PG_SOCKET_DIR:+-k "$PG_SOCKET_DIR"} ${preload}
  '';
in
{
  launchd.user.agents.postgresql = {
    # db postgres
    # user $USER
    # pwd none
    # port 5432
    # First start after the 17 -> 18 bump migrates ${oldDataDir} into ${dataDir};
    # if that fails it serves PG17 from ${oldDataDir} and retries on the next agent start.
    serviceConfig = {
      Label = "com.yqrashawn.postgresql";
      EnvironmentVariables = {
        LC_ALL = "en_US.UTF-8";
      };
      ProgramArguments = [ "${startScript}" ];
      RunAtLoad = true;
      KeepAlive = true;
      StandardErrorPath = "/tmp/postgresql-stderr.log";
      StandardOutPath = "/tmp/postgresql-stdout.log";
    };
  };
}
