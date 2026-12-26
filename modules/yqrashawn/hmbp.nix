{ config, lib, pkgs, ... }: {
  imports = [
    ./darwin/daemons/tailscale.nix
    ./darwin/daemons/github-runner.nix
  ];

  # matches the flake config name, so $HOST does too
  networking.hostName = "holybasil";
  # defaults to hostName; changing it would break ssh to Yvaines-MacBook-Pro.local
  networking.localHostName = "Yvaines-MacBook-Pro";

  # holy is not a .sops.yaml recipient and must not get these secrets (another user's)
  sops.secrets = lib.mkForce { };
}
