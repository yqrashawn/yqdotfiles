{
  description = "nix system configurations";

  nixConfig = {
    substituters = [
      "https://cache.nixos.org"
      "https://nix-community.cachix.org"
    ];
    trusted-substituters = [
      "https://cache.nixos.org"
      "https://nix-community.cachix.org"
    ];
    trusted-public-keys = [
      "cache.nixos.org-1:6NCHdD59X431o0gWypbMrAURkbJ16ZPMQFGspcDShjY="
      "nix-community.cachix.org-1:mB9FSh9qf2dCimDSUo8Zy7bkq5CX+/rkCWyvRCYg3Fs="
    ];
  };

  inputs = {
    devshell.url = "github:numtide/devshell";
    flake-utils.url = "github:numtide/flake-utils";
    # The last channel that builds for x86_64-darwin (mbpi); 26.11 dropped it
    darwin-intel.url = "github:nixos/nixpkgs/nixpkgs-26.05-darwin";
    nixpkgs-master.url = "github:nixos/nixpkgs/master";
    nixpkgs.url = "github:NixOS/nixpkgs/nixpkgs-unstable";
    clojure-lsp.url = "github:clojure-lsp/clojure-lsp";
    small.url = "github:nixos/nixpkgs/nixos-unstable-small";
    nixpkgs-sops.url = "github:NixOS/nixpkgs/478c8314389ef60a6286b825d8ab363ab62f73bd";
    sops-nix = {
      url = "github:Mic92/sops-nix";
      inputs.nixpkgs.follows = "nixpkgs";
    };
    emacs-overlay.url = "github:nix-community/emacs-overlay";
    emacs-custom-src = {
      url = "github:emacs-mirror/emacs/emacs-30.2";
      flake = false;
    };
    gws = {
      url = "github:googleworkspace/cli";
      inputs.nixpkgs.follows = "nixpkgs";
    };
    zed = {
      url = "github:zed-industries/zed";
      # inputs.nixpkgs.follows = "nixpkgs";
    };
    darwin = {
      url = "github:nix-darwin/nix-darwin/master";
      inputs.nixpkgs.follows = "nixpkgs";
    };
    home-manager = {
      url = "github:nix-community/home-manager/master";
      inputs.nixpkgs.follows = "nixpkgs";
    };
    # mbpi (x86_64-darwin) is pinned to 26.05, the last release supporting it
    darwin-intel-darwin = {
      url = "github:nix-darwin/nix-darwin/nix-darwin-26.05";
      inputs.nixpkgs.follows = "darwin-intel";
    };
    home-manager-intel = {
      url = "github:nix-community/home-manager/release-26.05";
      inputs.nixpkgs.follows = "darwin-intel";
    };
    clojure-deps-edn = {
      url = "github:practicalli/clojure-deps-edn";
      flake = false;
    };
    spacehammer = {
      url = "github:agzam/spacehammer";
      flake = false;
    };
    zsh-alias-tips = {
      url = "github:djui/alias-tips";
      flake = false;
    };
    tmux-conf = {
      url = "github:gpakosz/.tmux";
      flake = false;
    };
    zsh-autoquoter = {
      url = "github:ianthehenry/zsh-autoquoter";
      flake = false;
    };
    asdf-poetry = {
      url = "github:asdf-community/asdf-poetry";
      flake = false;
    };
    asdf-trivy = {
      url = "github:zufardhiyaulhaq/asdf-trivy";
      flake = false;
    };
    asdf-java = {
      url = "github:halcyon/asdf-java";
      flake = false;
    };
    asdf-clojure = {
      url = "github:halcyon/asdf-clojure";
      flake = false;
    };
    asdf-nodejs = {
      url = "github:asdf-vm/asdf-nodejs";
      flake = false;
    };
    asdf-python = {
      url = "github:danhper/asdf-python";
      flake = false;
    };
    asdf-ruby = {
      url = "github:asdf-vm/asdf-ruby";
      flake = false;
    };
    asdf-golang = {
      url = "github:kennyp/asdf-golang";
      flake = false;
    };
    # https://github.com/smashedtoatoms/asdf-sbcl
    asdf-sbcl = {
      url = "github:smashedtoatoms/asdf-sbcl";
      flake = false;
    };
    asdf-deno = {
      url = "github:asdf-community/asdf-deno";
      flake = false;
    };
    asdf-crystal = {
      url = "github:asdf-community/asdf-crystal";
      flake = false;
    };
    asdf-elixir = {
      url = "github:asdf-vm/asdf-elixir";
      flake = false;
    };
    asdf-haskell = {
      url = "github:asdf-community/asdf-haskell";
      flake = false;
    };
    asdf-janet = {
      url = "github:Jakski/asdf-janet";
      flake = false;
    };
    asdf-lua = {
      url = "github:Stratus3D/asdf-lua";
      flake = false;
    };
    asdf-ocaml = {
      url = "github:asdf-community/asdf-ocaml";
      flake = false;
    };
    asdf-chezscheme = {
      url = "github:asdf-community/asdf-chezscheme";
      flake = false;
    };
    asdf-bun = {
      url = "github:cometkim/asdf-bun";
      flake = false;
    };
    asdf-pnpm = {
      url = "github:jonathanmorley/asdf-pnpm";
      flake = false;
    };
    asdf-racket = {
      url = "github:asdf-community/asdf-racket";
      flake = false;
    };
    asdf-scala = {
      url = "github:asdf-community/asdf-scala";
      flake = false;
    };
    asdf-hashicorp = {
      url = "github:asdf-community/asdf-hashicorp";
      flake = false;
    };
    asdf-solidity = {
      url = "github:diegodorado/asdf-solidity";
      flake = false;
    };
    asdf-nim = {
      url = "github:asdf-community/asdf-nim";
      flake = false;
    };
    asdf-v = {
      url = "github:ndac-todoroki/asdf-v";
      flake = false;
    };
    asdf-yarn = {
      url = "github:twuni/asdf-yarn";
      flake = false;
    };
    asdf-zig = {
      url = "github:cheetah/asdf-zig";
      flake = false;
    };
    asdf-ninja = {
      url = "github:asdf-community/asdf-ninja";
      flake = false;
    };
    asdf-babashka = {
      url = "github:pitch-io/asdf-babashka";
      flake = false;
    };
    asdf-flyctl = {
      url = "github:chessmango/asdf-flyctl";
      flake = false;
    };
    asdf-uv = {
      url = "github:asdf-community/asdf-uv";
      flake = false;
    };
    asdf-lua-language-server = {
      url = "github:bellini666/asdf-lua-language-server";
      flake = false;
    };
    paradedb-src = {
      url = "github:paradedb/paradedb/v0.21.10";
      flake = false;
    };
    emacs-lsp-booster.url = "github:slotThe/emacs-lsp-booster-flake";
    parinfer-rust.url = "github:eraserhd/parinfer-rust";
    rep.url = "github:eraserhd/rep";
    worktrunk.url = "github:max-sixty/worktrunk";
    # nix-openclaw = {
    #   url = "github:openclaw/nix-openclaw";
    #   inputs.nixpkgs.follows = "nixpkgs";
    #   inputs.home-manager.follows = "home-manager";
    # };
    hexrgb = {
      type = "github";
      owner = "emacsmirror";
      repo = "hexrgb";
      flake = false;
    };
  };

  outputs =
    inputs@{
      self,
      nixpkgs,
      darwin,
      home-manager,
      sops-nix,
      flake-utils,
      ...
    }:
    let
      inherit (flake-utils.lib) eachDefaultSystem;
      inherit (builtins) listToAttrs map;

      # generate a base darwin configuration with the
      # specified hostname, overlays, and any extraModules applied
      mkDarwinConfig =
        {
          system,
          nixpkgs ? inputs.nixpkgs,
          darwin ? inputs.darwin,
          home-manager ? inputs.home-manager,
          baseModules ? [
            home-manager.darwinModules.home-manager
            sops-nix.darwinModules.sops
            ./modules/yqrashawn/darwin
          ],
          extraModules ? [ ],
        }:
        darwin.lib.darwinSystem {
          inherit system;
          modules = baseModules ++ extraModules;
          specialArgs = { inherit inputs nixpkgs darwin home-manager; };
        };
    in
    {
      checks = listToAttrs (
        # darwin checks
        (map (system: {
          name = system;
          value = {
            darwin = self.darwinConfigurations.yqrashawn.config.system.build.toplevel;
            # darwinServer =
            #   self.homeConfigurations.darwinServer.activationPackage;
          };
        }) nixpkgs.lib.platforms.darwin)
      );

      darwinConfigurations = {
        yqrashawn = mkDarwinConfig {
          system = "aarch64-darwin";
          extraModules = [
            ./profiles/yqrashawn.nix
            ./modules/yqrashawn/darwin/apps.nix
            { homebrew.prefix = "/opt/homebrew"; }
          ];
        };
        mini = mkDarwinConfig {
          system = "aarch64-darwin";
          extraModules = [
            ./profiles/mini.nix
            ./modules/yqrashawn/darwin/apps.nix
            ./modules/yqrashawn/mini.nix
            { homebrew.prefix = "/opt/homebrew"; }
          ];
        };
        studio = mkDarwinConfig {
          system = "aarch64-darwin";
          extraModules = [
            ./profiles/yqrashawn.nix
            ./modules/yqrashawn/darwin/apps.nix
            ./modules/yqrashawn/studio.nix
            { homebrew.prefix = "/opt/homebrew"; }
          ];
        };
        mbp = mkDarwinConfig {
          system = "aarch64-darwin";
          extraModules = [
            ./profiles/yqrashawn.nix
            ./modules/yqrashawn/darwin/apps.nix
            ./modules/yqrashawn/mbp.nix
            { homebrew.prefix = "/opt/homebrew"; }
          ];
        };
        holybasil = mkDarwinConfig {
          system = "aarch64-darwin";
          extraModules = [
            ./profiles/holybasil.nix
            ./modules/yqrashawn/darwin/happs.nix
            ./modules/yqrashawn/hmbp.nix
            { homebrew.prefix = "/opt/homebrew"; }
          ];
        };
        mbpi = mkDarwinConfig {
          system = "x86_64-darwin";
          nixpkgs = inputs.darwin-intel;
          darwin = inputs.darwin-intel-darwin;
          home-manager = inputs.home-manager-intel;
          extraModules = [
            ./profiles/mbpi.nix
            ./modules/yqrashawn/mbpi.nix
            { homebrew.prefix = "/usr/local"; }
          ];
        };
      };
    }
    //
      # add a devShell to this flake
      eachDefaultSystem (
        system:
        let
          inherit (lib.my) mapModules mapModulesRec mapHosts;
          # nixpkgs unstable (26.11) dropped x86_64-darwin
          nixpkgsFor = if system == "x86_64-darwin" then inputs.darwin-intel else inputs.nixpkgs;
          lib = nixpkgsFor.lib.extend (
            self: super: {
              my = import ./lib {
                inherit pkgs inputs;
                lib = self;
              };
            }
          );

          pkgs = import nixpkgsFor {
            inherit system;
            overlays = [ inputs.devshell.overlays.default ];
          };
          pyEnv = (
            pkgs.python3.withPackages (
              ps: with ps; [
                black
                pylint
                typer
                colorama
                shellingham
              ]
            )
          );
          sysdo = pkgs.writeShellScriptBin "sysdo" ''
            cd $PRJ_ROOT && ${pyEnv}/bin/python3 bin/do.py $@
          '';
        in
        {
          devShells.default = pkgs.devshell.mkShell {
            packages = with pkgs; [
              nixfmt
              pyEnv
              stylua
              treefmt
            ];
            commands = [
              {
                name = "sysdo";
                package = sysdo;
                category = "utilities";
                help = "perform actions on this repository";
              }
            ];
          };
        }
      );
}
