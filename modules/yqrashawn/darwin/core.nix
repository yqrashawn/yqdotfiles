{
  inputs,
  darwin,
  config,
  pkgs,
  ...
}:
{
  imports = [
    ./daemons
    ./user-agents # ./network.nix
  ];

  security.pki.certificateFiles =
    [
      "${pkgs.cacert}/etc/ssl/certs/ca-bundle.crt"
      "/etc/ssl/cert.pem"
    ]
    ++ (
      let
        # repo-relative (pure); certs/ is tracked in git
        certDir = ../../../certs;
      in
      builtins.map (f: "${certDir}/${f}") (builtins.attrNames (builtins.readDir certDir))
    );

  # environment setup
  environment = {
    pathsToLink = [
      "/share/zsh"
      "/share/hunspell"
      "/share/aspell"
      # "/share/postgresql"
    ];
    # loginShell = pkgs.zsh;
    # backupFileExtension = "backup";
    etc = {
      darwin.source = "${darwin}";
      profile = {
        source = ./root-profile;
      };
    };
    variables = {
      EDITOR = "emacsclient";
      LSP_USE_PLISTS = "true";
      # HTTPS_PROXY = "http://127.0.0.1:6152";
      # HTTP_PROXY = "http://127.0.0.1:6152";
      # ALL_PROXY = "socks5://127.0.0.1:6153";
    };

    # launchDaemons = {
    #   "limit.maxfile.plist" = { source = ./limit.maxfile.plist; };
    #   "limit.maxproc.plist" = { source = ./limit.maxproc.plist; };
    #   "set-nix-path.plist" = { source = ./set-nix-path.plist; };
    # };

    # Use a custom configuration.nix location.
    # $ darwin-rebuild switch -I darwin-config=$HOME/.config/nixpkgs/darwin/configuration.nix

    # packages installed in system profile
    systemPackages = with pkgs; [
      # pinned separately: sops >= 3.12 needed for post-quantum age identities.
      # nixpkgs-sops (26.11) dropped x86_64-darwin, so that host keeps pkgs.sops.
      (
        if stdenv.hostPlatform.isAarch64 then
          inputs.nixpkgs-sops.legacyPackages.${stdenv.hostPlatform.system}.sops
        else
          sops
      )
    ];
  };

  nix.enable = true;
  nix.nixPath = [ "darwin=/etc/${config.environment.etc.darwin.target}" ];

  # auto manage nixbld users with nix darwin
  programs.gnupg.agent = {
    enable = true;
    enableSSHSupport = true;
  };

  programs.info.enable = true;
  programs.man.enable = true;

  # Auto upgrade nix package and the daemon service.
  # services.yabai = {
  #   enable = true;
  #   enableScriptingAddition = true;
  # };

  # Used for backwards compatibility, please read the changelog before changing.
  # $ darwin-rebuild changelog
  system = {
    primaryUser = config.user.name;
    # stateVersion = 4;
    defaults = {
      NSGlobalDomain = {
        ApplePressAndHoldEnabled = false;
        AppleKeyboardUIMode = 3; # full keyboard control
        _HIHideMenuBar = false; # auto hide menubar
      };

      ".GlobalPreferences" = {
        "com.apple.sound.beep.sound" = "/System/Library/Sounds/Funk.aiff";
      };

      dock = {
        autohide = true;
        launchanim = false;
        orientation = "bottom";
      };
      trackpad = {
        Clicking = true;
        TrackpadThreeFingerDrag = true;
      };
    };
    keyboard = {
      enableKeyMapping = true;
      remapCapsLockToControl = true;
    };
  };

  documentation = {
    enable = true;
    doc.enable = true;
    info.enable = true;
    man.enable = true;
  };
}
