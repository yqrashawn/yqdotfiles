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

  # postgresql and redis stay on: the cchp CI runners' unit tests need both.

  # No GUI casks for server use, keep CLI brews
  homebrew.casks = lib.mkForce [ ];

  # No fonts needed for headless server
  fonts.packages = lib.mkForce [ ];
}
