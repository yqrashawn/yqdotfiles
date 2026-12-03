{
  nixpkgs,
  config,
  lib,
  pkgs,
  ...
}:
{
  nixpkgs.config = import ./config.nix;

  nix = {
    package = pkgs.nix;
    settings = {
      keep-outputs = true;
      keep-derivations = true;
      experimental-features = [
        "nix-command"
        "flakes"
      ];
      extra-platforms = [
        "x86_64-darwin"
        "aarch64-darwin"
      ];
      trusted-users = [
        "${config.user.name}"
        "root"
        "@admin"
        "@wheel"
      ];
      max-jobs = 8;
      # cache.nixos.org (url and key) is added by nix-darwin itself
      substituters = [ "https://nix-community.cachix.org" ];
      trusted-substituters = [
        "https://cache.nixos.org"
        "https://nix-community.cachix.org"
      ];
      trusted-public-keys = [
        "nix-community.cachix.org-1:mB9FSh9qf2dCimDSUo8Zy7bkq5CX+/rkCWyvRCYg3Fs="
      ];
    };

    gc = {
      automatic = true;
      options = "--delete-older-than 7d";
    };
    # readOnlyStore = true;
    nixPath = builtins.map (source: "${source}=/etc/${config.environment.etc.${source}.target}") [
      "home-manager"
      "nixpkgs"
    ];

    registry = {
      nixpkgs = {
        from = {
          id = "nixpkgs";
          type = "indirect";
        };
        flake = nixpkgs;
      };
    };
  };
}
