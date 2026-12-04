{
  inputs,
  config,
  lib,
  pkgs,
  ...
}:
let
  home = "${if pkgs.stdenvNoCC.hostPlatform.isDarwin then "/Users" else "/home"}/${config.user.name}";
  overlays = final: prev: import ../../overlays/default.nix { inherit final prev pkgs; };
in
{
  nixpkgs.overlays = [
    overlays
    inputs.zed.overlays.default
    inputs.emacs-lsp-booster.overlays.default
    # inputs.nix-openclaw.overlays.default
    (
      final: prev:
      # upstream reads `final.system` (deprecated alias that warns)
      if prev.stdenv.hostPlatform.isAarch64 then
        inputs.clojure-lsp.overlays.default (final // { system = final.stdenv.hostPlatform.system; }) prev
      else
        { }
    )
    inputs.emacs-overlay.overlays.default
    (final: prev: {
      emacs30-overlay =
        (prev.emacs-git.override {
          # headless hosts (mbpi) build a terminal-only Emacs: Cocoa NS/xwidgets sources fail to compile on nixpkgs 26.05 x86_64-darwin
          withNS = !config.my.headless;
          noGui = config.my.headless;
          withSQLite3 = true;
          withWebP = true;
          withImageMagick = !config.my.headless; # asserts withX || withNS
          # withXwidgets = true;
          # withNativeCompilation = false;
          withNativeCompilation = true;
          withTreeSitter = true;
          withMailutils = true;
          withCsrc = true;
        }).overrideAttrs
          (old: {
            name = "emacs30";
            version = "30.2-${inputs.emacs-custom-src.shortRev}";
            src = inputs.emacs-custom-src;
            patches = old.patches ++ [ ];
            # tree-sitter 0.27 removed ts_language_version (now ts_language_abi_version)
            postPatch = (old.postPatch or "") + ''
              substituteInPlace src/treesit.c \
                --replace-fail "ts_language_version (" "ts_language_abi_version ("
            '';
            buildInputs = old.buildInputs ++ [ ];
            configureFlags = old.configureFlags ++ lib.optional (!config.my.headless) "--with-xwidgets";
            # withMacport = true;
            # macportVersion = "master";
            # webkitgtk = true;
            # texinfo = true;
            # autoreconfHook = true;
          });
    })
    # lightpanda - headless browser for AI agents
    (final: prev: {
      lightpanda = prev.stdenv.mkDerivation rec {
        pname = "lightpanda";
        version = "0.2.6";
        src = prev.fetchurl {
          url = "https://github.com/lightpanda-io/browser/releases/download/v${version}/lightpanda-${
            if prev.stdenv.hostPlatform.isAarch64 then "aarch64" else "x86_64"
          }-${if prev.stdenv.hostPlatform.isDarwin then "macos" else "linux"}";
          sha256 =
            if prev.stdenv.hostPlatform.isAarch64 then
              "sha256-6fdqFy/XAQi1sj8S0qC0LjfDbfaszOXoD8OVhc4/lcE="
            else
              "sha256-Nt7v+b3xJwnJDIJpdCLk/IPz33wtnkf4SyZChEbVvDY=";
        };
        dontUnpack = true;
        dontBuild = true;
        installPhase = ''
          install -Dm755 $src $out/bin/lightpanda
        '';
        meta = with prev.lib; {
          description = "Open-source headless browser for AI agents";
          homepage = "https://github.com/lightpanda-io/browser";
          platforms = [
            "aarch64-darwin"
            "x86_64-darwin"
          ];
        };
      };
    })
    # buildkite-agent v4 on x86_64-darwin only: nixpkgs-26.05-darwin is still on
    # the 3.x line, while unstable (aarch64 hosts) ships 4.x. Overriding the
    # attribute name itself is deliberate: the launchd module and common.nix
    # systemPackages both read `pkgs.buildkite-agent`.
    (final: prev: {
      buildkite-agent =
        if prev.stdenv.hostPlatform.isAarch64 then
          prev.buildkite-agent
        else
          prev.stdenv.mkDerivation rec {
            pname = "buildkite-agent";
            version = "4.0.3";
            src = prev.fetchurl {
              url = "https://github.com/buildkite/agent/releases/download/v${version}/buildkite-agent-darwin-amd64-${version}.tar.gz";
              hash = "sha256-LuHIn7pgMyl7FU4G8FgvSBpS9EHWZY7r8sQGxEp49uI=";
            };
            sourceRoot = ".";
            dontBuild = true;
            installPhase = ''
              install -Dm755 buildkite-agent $out/bin/buildkite-agent
            '';
            meta = with prev.lib; {
              description = "Buildkite agent - runs CI jobs on self-hosted machines";
              homepage = "https://github.com/buildkite/agent";
              platforms = platforms.darwin;
              mainProgram = "buildkite-agent";
            };
          };
    })
    # loki-mcp: MCP server for Loki
    (final: prev: {
      loki-mcp = prev.buildGoModule rec {
        pname = "loki-mcp";
        version = "0.6.0";
        src = prev.fetchFromGitHub {
          owner = "grafana";
          repo = "loki-mcp";
          rev = "v${version}";
          hash = "sha256-rRnKsE/jiOcvLZ8keN+i5X3nw8Hyx4wdq6w6EpAPjZ0=";
        };
        vendorHash = "sha256-xu9/BBKiUMNUhQQZCaifCoYtu0fkXqyx2aZUGQh2hGQ=";
        ldflags = [ "-s" "-w" ];
        doCheck = false;
      };
    })
    # mcp-prometheus: MCP server for Prometheus
    (final: prev: {
      mcp-prometheus = prev.buildGoModule rec {
        pname = "mcp-prometheus";
        version = "0.1.2";
        src = prev.fetchFromGitHub {
          owner = "giantswarm";
          repo = "mcp-prometheus";
          rev = "v${version}";
          hash = "sha256-FCplEr+6ZjdPzpVuiRSIq1HCEYMyuq6uImJBh1BhtA4=";
        };
        vendorHash = "sha256-jCW5cL/d1CJVIZE++YVtDACIemGeGQr37OJYhgMCXsA=";
        ldflags = [ "-s" "-w" ];
      };
    })
    # worktrunk
    (final: prev: {
      # upstream flake has no x86_64-darwin output; fall back to nixpkgs there
      worktrunk =
        inputs.worktrunk.packages.${prev.stdenv.hostPlatform.system}.default or prev.worktrunk;
    })
    # channels
    (final: prev: {
      # expose other channels via overlays
      small = import inputs.small { system = prev.stdenv.hostPlatform.system; };
      darwin-intel = import inputs.darwin-intel { system = prev.stdenv.hostPlatform.system; };
      # nixpkgs master dropped x86_64-darwin (26.11); mbpi takes its "masters" from 26.05
      masters = import (
        if prev.stdenv.hostPlatform.isx86_64 then inputs.darwin-intel else inputs.nixpkgs-master
      ) { system = prev.stdenv.hostPlatform.system; };
      # old = import inputs.old { system = prev.system; };
    })
  ];
}
