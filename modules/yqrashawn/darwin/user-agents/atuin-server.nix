{ config, lib, pkgs, ... }:

{
  launchd.user.agents.atuin-server = {
    serviceConfig = {
      Label = "com.yqrashawn.atuin-server";
      ProgramArguments = [
        "${pkgs.atuin}/bin/atuin"
        "server"
        "start"
      ];
      RunAtLoad = true;
      KeepAlive = true;
      StandardErrorPath = "/tmp/atuin-server-stderr.log";
      StandardOutPath = "/tmp/atuin-server-stdout.log";
    };
  };
}
