{ config, lib, pkgs, ... }:

{
  launchd.user.agents.atuin-daemon = {
    serviceConfig = {
      Label = "com.yqrashawn.atuin-daemon";
      ProgramArguments = [
        "${pkgs.atuin}/bin/atuin"
        "daemon"
      ];
      RunAtLoad = true;
      KeepAlive = true;
      StandardErrorPath = "/tmp/atuin-daemon-stderr.log";
      StandardOutPath = "/tmp/atuin-daemon-stdout.log";
    };
  };
}
