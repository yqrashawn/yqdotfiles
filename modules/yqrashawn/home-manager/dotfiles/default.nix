{
  inputs,
  config,
  pkgs,
  lib,
  ...
}:
{
  home.file = {
    hammerspoon = {
      source = inputs.spacehammer;
      target = ".hammerspoon";
      recursive = true;
    };
    # Spoons = {
    #   source = ./Spoons;
    #   target = ".hammerspoon/Spoons";
    #   recursive = true;
    # };
    # spacehammer = {
    #   source = ./.spacehammer;
    #   target = ".spacehammer";
    #   recursive = true;
    # };
    asdf = {
      source = ./.asdfrc;
      target = ".asdfrc";
    };
    ripgrep = {
      source = ./.ripgreprc;
      target = ".ripgreprc";
    };
    editorconfig = {
      source = ./.editorconfig;
      target = ".editorconfig";
    };
    local-bins = {
      source = ./local-bins;
      target = "local/bin";
      recursive = true;
    };
    # inputrc = {
    #   srouce = ./.inputrc;
    #   target = ".inputrc";
    # };
    raycast = lib.mkIf pkgs.stdenvNoCC.hostPlatform.isDarwin {
      source = ./raycast;
      target = ".local/bin/raycast";
      recursive = true;
    };
    zfunc = {
      source = ./zfunc;
      target = ".zfunc";
      recursive = true;
    };
    percol = {
      source = ./.percol.d;
      target = ".percol.d";
      recursive = true;
    };
    datomic = {
      source = ./.datomic;
      target = ".datomic";
      recursive = true;
    };
    prettier = {
      source = ./.prettierrc;
      target = ".perttierrc";
    };
    tern = {
      source = ./.tern-config;
      target = ".tern-config";
    };
    textlint = {
      source = ./.textlintrc;
      target = ".textlintrc";
    };
    # tridactyl = {
    #   source = ./.tridactylrc;
    #   target = ".tridactylrc";
    # };
    nvm = {
      source = ./.nvmrc;
      target = ".nvmrc";
    };
    gmailieer1 = {
      source = ./gmailieer.main.json;
      target = "mail/namy.19@gmail.com/.gmailieer.json";
    };
    gmailieer2 = {
      source = ./gmailieer.2.json;
      target = "mail/yqrashawn@gmail.com/.gmailieer.json";
    };
    shadow-cljs = {
      source = ./shadow-cljs.edn;
      target = ".shadow-cljs/config.edn";
    };
    gpg-pinentry-auto = {
      source = pkgs.writeShellScript "pinentry-auto" ''
        if echo "''${PINENTRY_USER_DATA:-}" | grep -q "USE_CURSES=1"; then
          exec ${pkgs.pinentry-curses}/bin/pinentry-curses "$@"
        else
          exec ${pkgs.pinentry_mac}/Applications/pinentry-mac.app/Contents/MacOS/pinentry-mac "$@"
        fi
      '';
      target = ".gnupg/pinentry-auto";
    };
    gpg-agent-conf =
      let
        # 60 days, one binding for all four caches. The ssh pair was simply
        # missing until #167, so it ran on gpg-agent's 1800s/7200s defaults;
        # binding the value once keeps the four from diverging again.
        #
        # The ssh pair is not inert, despite this conf carrying no
        # enable-ssh-support: per the GnuPG manual, "On Unix platforms the
        # OpenSSH Agent protocol is always enabled, but gpg-agent will only set
        # the SSH_AUTH_SOCK variable if the option enable-ssh-support is
        # given." The socket is served either way, and prezto's ssh module
        # symlinks ~/.cache/prezto/ssh-agent.sock to whatever live
        # SSH_AUTH_SOCK it finds, so interactive shells reach gpg-agent.
        #
        # 60 days on the ssh side is the owner's explicit choice, made after
        # being shown the exposure: once unlocked, each keygrip in
        # ~/.gnupg/sshcontrol can authenticate for any local process running as
        # this user, with no prompt, for the full period. As of 2026-09-17 that
        # file holds 5 entries, all with per-entry TTL 0 (so the global default
        # governs) and none with the confirm flag. Add `confirm` to those
        # entries to get a prompt per use; sshcontrol is not managed here, so
        # that is a manual edit.
        #
        # Keep this prose out of the `text` heredoc below: it is
        # content-hashed, so a comment edit would change the store path and
        # fire the onChange kill, flushing both caches for a docs-only change.
        cacheTtl = "5184000";
      in
      {
        source = pkgs.writeTextFile {
          name = "gpg-agent.conf";
          text = ''
            default-cache-ttl ${cacheTtl}
            max-cache-ttl ${cacheTtl}
            default-cache-ttl-ssh ${cacheTtl}
            max-cache-ttl-ssh ${cacheTtl}
            allow-emacs-pinentry
            allow-loopback-pinentry
            pinentry-program ${config.home.homeDirectory}/.gnupg/pinentry-auto
          '';
        };
        target = ".gnupg/gpg-agent.conf";
        # A full restart, not reloadagent: SIGHUP does not apply every option in
        # this file (allow-loopback-pinentry among them). Killing is the whole
        # hook; the agent is autostarted again by the next gpg command, or by the
        # next shell (nix-darwin's extraInit runs updatestartuptty).
        #
        # The kill costs more than the gpg cache: this agent also serves ssh
        # (see above), so it drops the ssh key cache and removes the socket
        # that SSH_AUTH_SOCK names in already-open shells. Recovery is not
        # automatic for every shell — only a new top-level login shell re-runs
        # nix-darwin's gpg-connect-agent, since set-environment is gated on an
        # exported __NIX_DARWIN_SET_ENVIRONMENT_DONE. An interactive zsh that
        # starts while the socket is missing has prezto start a plain
        # ssh-agent and repoint ~/.cache/prezto/ssh-agent.sock at it, away
        # from gpg-agent, until something puts it back. Accepted because the
        # config has to take effect and reloadagent cannot apply all of it.
        #
        # gpgconf --kill returns when the agent acknowledges, not when it has
        # exited, so a shell starting in that sub-millisecond window can autostart
        # a replacement whose socket the dying agent then unlinks. Self-healing on
        # the next gpg call; not worth a wait loop (see #160-#163).
        onChange = ''
          ${pkgs.coreutils}/bin/timeout 10 ${pkgs.gnupg}/bin/gpgconf --kill gpg-agent >/dev/null \
            || echo "warning: could not kill gpg-agent (exit $?; 124 means it hung)." \
              "It keeps the old config until it exits — retry 'gpgconf --kill gpg-agent'." >&2
        '';
      };
    lein = {
      source = ./.lein;
      target = ".lein";
      recursive = true;
    };
    osascript = {
      source = ./osascript;
      target = "osascript";
      recursive = true;
    };
    tabnine = {
      source = ./TabNine.toml;
      target = "Library/Preferences/TabNine/TabNine.toml";
    };
    # gitignoreglobal = {
    #   source = ./gitignore_global;
    #   target = ".gitignore_global";
    # };
    mailcap = {
      source = ./.mailcap;
      target = ".mailcap";
    };
    mdl = {
      source = ./.mdlrc;
      target = ".mdlrc";
    };
    sbclrc = {
      source = ./.sbclrc;
      target = ".sbclrc";
    };
    phoenix = {
      source = ./.phoenix.js;
      target = ".phoenix.js";
    };
    asdf-trivy = {
      source = inputs.asdf-trivy;
      target = "./.asdf/plugins/trivy";
      recursive = true;
    };
    asdf-java = {
      source = inputs.asdf-java;
      target = "./.asdf/plugins/java";
      recursive = true;
    };
    asdf-poetry = {
      source = inputs.asdf-poetry;
      target = "./.asdf/plugins/poetry";
      recursive = true;
    };
    asdf-clojure = {
      source = inputs.asdf-clojure;
      target = "./.asdf/plugins/clojure";
      recursive = true;
    };
    asdf-nodejs = {
      source = inputs.asdf-nodejs;
      target = "./.asdf/plugins/nodejs";
      recursive = true;
    };
    asdf-ruby = {
      source = inputs.asdf-ruby;
      target = "./.asdf/plugins/ruby";
      recursive = true;
    };
    asdf-python = {
      source = inputs.asdf-python;
      target = "./.asdf/plugins/python";
      recursive = true;
    };
    asdf-golang = {
      source = inputs.asdf-golang;
      target = "./.asdf/plugins/golang";
      recursive = true;
    };
    asdf-nim = {
      source = inputs.asdf-nim;
      target = "./.asdf/plugins/nim";
      recursive = true;
    };
    asdf-janet = {
      source = inputs.asdf-janet;
      target = "./.asdf/plugins/janet";
      recursive = true;
    };
    asdf-bun = {
      source = inputs.asdf-bun;
      target = "./.asdf/plugins/bun";
      recursive = true;
    };
    bunfig = {
      source = ./bunfig.toml;
      target = ".bunfig.toml";
    };
    bun-preload = {
      source = ./bun-preload.ts;
      target = ".bun-preload.ts";
    };
    asdf-yarn = {
      source = inputs.asdf-yarn;
      target = "./.asdf/plugins/yarn";
      recursive = true;
    };
    asdf-pnpm = {
      source = inputs.asdf-pnpm;
      target = "./.asdf/plugins/pnpm";
      recursive = true;
    };
    asdf-deno = {
      source = inputs.asdf-deno;
      target = "./.asdf/plugins/deno";
      recursive = true;
    };
    asdf-ninja = {
      source = inputs.asdf-ninja;
      target = "./.asdf/plugins/ninja";
      recursive = true;
    };
    asdf-chezscheme = {
      source = inputs.asdf-chezscheme;
      target = "./.asdf/plugins/chezscheme";
      recursive = true;
    };
    asdf-v = {
      source = inputs.asdf-v;
      target = "./.asdf/plugins/v";
      recursive = true;
    };
    asdf-solidity = {
      source = inputs.asdf-solidity;
      target = "./.asdf/plugins/solidity";
      recursive = true;
    };
    asdf-racket = {
      source = inputs.asdf-racket;
      target = "./.asdf/plugins/racket";
      recursive = true;
    };
    asdf-scala = {
      source = inputs.asdf-scala;
      target = "./.asdf/plugins/scala";
      recursive = true;
    };
    asdf-zig = {
      source = inputs.asdf-zig;
      target = "./.asdf/plugins/zig";
      recursive = true;
    };
    asdf-babashka = {
      source = inputs.asdf-babashka;
      target = "./.asdf/plugins/babashka";
      recursive = true;
    };
    asdf-flyctl = {
      source = inputs.asdf-flyctl;
      target = "./.asdf/plugins/flyctl";
      recursive = true;
    };
    asdf-uv = {
      source = inputs.asdf-uv;
      target = "./.asdf/plugins/uv";
      recursive = true;
    };
    asdf-lua = {
      source = inputs.asdf-lua;
      target = "./.asdf/plugins/lua";
      recursive = true;
    };
    asdf-lua-language-server = {
      source = inputs.asdf-lua-language-server;
      target = "./.asdf/plugins/lua-language-server";
      recursive = true;
    };
    asdf-haskell = {
      source = inputs.asdf-haskell;
      target = "./.asdf/plugins/haskell";
      recursive = true;
    };
    asdf-elixir = {
      source = inputs.asdf-elixir;
      target = "./.asdf/plugins/elixir";
      recursive = true;
    };
    asdf-ocaml = {
      source = inputs.asdf-ocaml;
      target = "./.asdf/plugins/ocaml";
      recursive = true;
    };
    asdf-crystal = {
      source = inputs.asdf-crystal;
      target = "./.asdf/plugins/crystal";
      recursive = true;
    };
    asdf-sbcl = {
      source = inputs.asdf-sbcl;
      target = "./.asdf/plugins/sbcl";
      recursive = true;
    };
    # npmrc = {
    #   text = ''
    #     prefix = ${config.home.sessionVariables.NODE_PATH};
    #   '';
    #   target = ".npmrc";
    # };
  };

  xdg.enable = true;
  xdg.configFile = {
    "nixpkgs/config.nix".source = ../../config.nix;
    # atuin = {
    #   source = ./atuin.toml;
    #   target = "atuin/config.toml";
    # };
    # atuin-server = {
    #   source = ./atuin-server.toml;
    #   target = "atuin/server.toml";
    # };
    kitty-light = {
      source = "${pkgs.kitty-themes}/share/kitty-themes/themes/Modus_Operandi.conf";
      target = "kitty/light-theme.auto.conf";
    };
    kitty-dark = {
      source = "${pkgs.kitty-themes}/share/kitty-themes/themes/Modus_Vivendi.conf";
      target = "kitty/dark-theme.auto.conf";
    };
    topgrade = {
      source = ./topgrade.toml;
      target = "topgrade.toml";
    };
    bblib = {
      source = ./bblib;
      recursive = true;
    };
    sketchybar = {
      source = ./sketchybar;
      recursive = true;
    };
    # "enchant" = {
    #   source = ./enchant;
    #   recursive = true;
    # };
    # "enchant/hunspell" = {
    #   source = ./enchant;
    #   recursive = true;
    # };
    ".zsh.d" = {
      source = ./.zsh.d;
      recursive = true;
    };
    "broot/conf.hjson" = {
      source = ./broot.hjson;
    };
    ".lsp/config.edn" = {
      source = ./lsp.edn;
    };
    alacritty = lib.mkIf pkgs.stdenvNoCC.hostPlatform.isDarwin {
      source = ./alacritty;
      recursive = true;
    };
    clojure = {
      source = inputs.clojure-deps-edn;
      target = "./clojure";
      recursive = true;
    };
    clojure-lsp = {
      source = ./clojure_lsp.edn;
      target = "./clojure-lsp/config.edn";
    };
    "mpv/mpv.conf" = {
      source = ./mpv.conf;
    };
    "husky/init.sh" = {
      source = ./.huskyrc;
    };
    "claude/cclsp.json" = {
      source = ./cclsp.json;
    };
    "process-compose/shortcuts.yaml" = {
      source = ./process-compose-shortcuts.yaml;
    };
    # yarn-global = {
    #   source = ./package.json;
    #   target = "./yarn/global/package.json";
    # };
  };
}
