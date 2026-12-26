{ config, lib, pkgs, ... }: {
  imports = [ ./darwin/daemons/tailscale.nix ];
  # holy's Nix install is from 2022, so its nixbld group has GID 30000
  ids.gids.nixbld = 30000;
}
