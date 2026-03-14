{
  config,
  lib,
  pkgs,
  ...
}:
{
  imports = [ ./yqrashawn.nix ];

  programs.git.signing.signByDefault = lib.mkForce false;

  programs.ssh = {
    enable = true;
    enableDefaultConfig = false;
    matchBlocks."*" = {
      extraOptions = {
        UseKeychain = "yes";
        AddKeysToAgent = "yes";
      };
    };
  };
}
