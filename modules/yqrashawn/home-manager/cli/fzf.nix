{ config, lib, pkgs, options, ... }:

let
  useSkim = false;
  useFzf = !useSkim;
  fuzz = let fd = "${pkgs.fd}/bin/fd";
  in rec {
    defaultCommand = "${fd} -H --type f";
    defaultOptions = [ "--height 50%" ];
    fileWidgetCommand = "${defaultCommand}";
    fileWidgetOptions = [
      "--preview '${pkgs.bat}/bin/bat --color=always --plain --line-range=:200 {}'"
    ];
    changeDirWidgetCommand = "${fd} --type d";
    changeDirWidgetOptions =
      [ "--preview '${pkgs.tree}/bin/tree -C {} | head -200'" ];
    # historyWidgetOptions = [ "--tac" "--exact" ];
    historyWidgetOptions = [ ];
  };
in {
  programs.skim = {
    enable = useSkim;
    enableBashIntegration = useSkim;
    enableZshIntegration = useSkim;
    enableFishIntegration = useSkim;
  } // fuzz;

  programs.fzf = {
    enable = useFzf;
    enableBashIntegration = useFzf;
    # enableZshIntegration = useFzf;
    enableZshIntegration = false;
    enableFishIntegration = useFzf;
  } // (if options.programs.fzf ? historyWidget then
    # home-manager master renamed the *Widget{Command,Options} options;
    # release-26.05 (mbpi) still only has the old names
    (removeAttrs fuzz [ "fileWidgetCommand" "fileWidgetOptions" "changeDirWidgetCommand" "changeDirWidgetOptions" "historyWidgetOptions" ]) // {
      fileWidget = { command = fuzz.fileWidgetCommand; options = fuzz.fileWidgetOptions; };
      changeDirWidget = { command = fuzz.changeDirWidgetCommand; options = fuzz.changeDirWidgetOptions; };
      historyWidget.options = fuzz.historyWidgetOptions;
    }
  else fuzz);
}
