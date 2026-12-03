{
  config,
  lib,
  pkgs,
  ...
}:
{
  imports = [
    ./darwin/daemons/tailscale-utun.nix
    ./darwin/user-agents/buildkite-agent.nix
    ./darwin/daemons/github-runner.nix
  ];

  networking.hostName = "mbpi";

  # mbpi has newer Nix install with GID 350 for nixbld group
  ids.gids.nixbld = 350;

  # Skips the dark-light, syncmail and grafana stack user agents
  my.headless = true;

  # nixpkgs 26.05 removed the nodePackages set; common.nix still reads from it
  # (rewritten when nixpkgs is bumped), so expose the top-level equivalents.
  nixpkgs.overlays = [
    (final: prev: {
      nodePackages = {
        surge = prev.surge-cli;
        inherit (prev)
          js-beautify
          stylelint
          typescript
          eslint_d
          markdownlint-cli2
          prettier
          nodemon
          serve
          textlint
          textlint-rule-write-good
          texlab
          ;
      };
    })
  ];

  # postgresql and redis stay on: the cchp CI runners' unit tests need both.

  # No GUI casks for server use, keep CLI brews
  homebrew.casks = lib.mkForce [ ];

  # No fonts needed for headless server
  fonts.packages = lib.mkForce [ ];
}
