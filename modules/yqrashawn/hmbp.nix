{ config, lib, pkgs, ... }: {
  imports = [ ./darwin/daemons/tailscale.nix ];

  # holy is not a .sops.yaml recipient and must not get these secrets (another user's)
  sops.secrets = lib.mkForce { };
}
