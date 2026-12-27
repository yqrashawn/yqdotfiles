{
  config,
  lib,
  pkgs,
  ...
}:
{
  networking.hostName = "mini";

  # App Nap throttles Surge, the LAN gateway, once Screen Sharing disconnects.
  # Nothing on this always-on host should be napped. Apps read it at launch.
  system.defaults.CustomUserPreferences.NSGlobalDomain.NSAppSleepDisabled = true;

  imports = [
    ./darwin/daemons/tailscale.nix
    ./darwin/daemons/kill-bootpd.nix
    ./darwin/daemons/adguard-home-with-proxy.nix
    ./darwin/user-agents/restart-miniser-container.nix
    ./darwin/user-agents/bind-nextdns-ip.nix
    ./darwin/user-agents/atuin-server.nix
    ./darwin/user-agents/buildkite-agent.nix
    ./darwin/daemons/github-runner.nix
    # ./darwin/openclaw.nix
  ];
}
