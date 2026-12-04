{
  config,
  lib,
  pkgs,
  ...
}:

let
  home = config.home.homeDirectory;
in
{
  programs.direnv = {
    enable = true;
    config = {
      global = {
        load_dotenv = true;
      };
      whitelist = {
        prefix = [
          "${home}/workspace/office"
          "${home}/workspace/home"
          "${home}/Dropbox/sync/scripts/mcp"
          "${home}/Library/CloudStorage/Dropbox/sync/scripts/mcp"
          "${home}/.local/share/buildkite-agent/builds"
        ];
        exact = [ "${home}/miniser" ];
      };
    };
    enableBashIntegration = true;
    enableZshIntegration = true;
    nix-direnv.enable = true;
  };
}
