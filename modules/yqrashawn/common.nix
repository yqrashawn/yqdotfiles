{
  inputs,
  nixpkgs,
  home-manager,
  config,
  pkgs,
  emacs,
  ...
}:
let
  masters = with pkgs.masters; [
    gitleaks
    trufflehog
    zsh-fzf-tab
    zsh-forgit
    zsh-f-sy-h
    zsh-autopair
    # flyctl
  ];
  emacs = pkgs.callPackage ./emacs {
    emacs = pkgs.emacs30-overlay;
    inherit inputs;
  };
in
{
  imports = [
    ./primary.nix
    ./nixpkgs.nix
    ./overlays.nix
    ./etc-zsh.nix
  ];

  # user -> users.users.<primary user>
  user = {
    description = "Rashawn Zhang";
    home = "${if pkgs.stdenvNoCC.hostPlatform.isDarwin then "/Users" else "/home"}/${config.user.name}";
    shell = pkgs.zsh;
  };

  # bootstrap home manager using system config
  # hm -> home-manager.users.<primary user>
  hm = import ./home-manager/default.nix;

  # let nix manage home-manager profiles and use global nixpkgs
  home-manager = {
    extraSpecialArgs = { inherit inputs; };
    useGlobalPkgs = true;
    useUserPackages = true;
    backupFileExtension = "backup";
  };

  # environment setup
  environment = {
    systemPackages =
      with pkgs;
      [
        doxygen
        aliyun-cli
        difftastic
        streamlink
        you-get
        black
        mpv-unwrapped
        groff
        tailscale
        lefthook
        git-filter-repo
        eask-cli
        # firefox-devedition
        lzip
        # clojure-lsp  # moved to apps.nix/happs.nix (not needed on mbpi server)
        notmuch
        # zed-editor
        emacs-lsp-booster
        (curl.override (args: {
          brotliSupport = true;
        }))
        # curl
        k6
        xcodes
        jsonnet
        atuin
        inputs.parinfer-rust.packages.${pkgs.stdenv.hostPlatform.system}.default
        inputs.rep.packages.${pkgs.stdenv.hostPlatform.system}.default
        # ntfy
        postgresql
        # rtx
        imagemagick
        yt-dlp
        qbittorrent
        cloudflared
        # awscli2
        # zellij
        kitty-themes
        # (docker.override (args: {
        #   buildxSupport = true;
        #   composeSupport = true;
        # }))
        # nyxt
        # docker-compose
        # docker-buildx
        # mutagen
        # mutagen-compose
        # colima
        docker-credential-helpers
        # isync-isync
        (isync.override { withCyrusSaslXoauth2 = true; })
        msmtp
        mkcert
        emacs
        ispell
        joker
        leiningen
        golangci-lint
        golangci-lint-langserver
        # obb
        # nbb

        # tools
        vim
        cachix
        tmux
        lnav
        mu
        # macvim # use vim
        # bitwarden-cli # failed
        rbw
        sqlite
        # sketchybar

        # cli tools
        noti
        ripgrep
        # ripgrep-all
        ugrep
        bfs
        woff2
        zola
        git-interactive-rebase-tool
        btop
        gh
        # fnm
        gmailctl
        shellcheck
        proselint
        trash-cli
        delta
        entr
        # proxychains # build failed
        # proxychains-ng # no m1 support
        dust
        man
        duf # du
        yq
        fd
        q
        ctags
        # gitui
        # httpie # failed to build
        # procs # ps
        bottom # btm htop
        nix-tree
        # nix-linter # build failed
        httpstat
        curlie
        # act
        # glances # htop
        xh # httpie
        shfmt
        pgformatter
        sqlfluff
        aspell
        aspellDicts.en
        hunspell
        hunspellDicts.en_US-large
        ccache
        dotenv-linter # failed
        reattach-to-user-namespace
        terminal-notifier
        (pkgs.enchant_2 or pkgs.enchant2)
        w3m
        # starship
        broot # ranger
        # fasd
        # fzf
        coreutils-full
        findutils # xargs
        gnused
        pngquant
        optipng
        rbenv
        jless # json viewer
        less
        # zoxide # fasd
        lazygit
        # git-branchless
        # watchexec
        wget
        # curl
        rsync
        # treefmt
        # grip # markdown preview, failed to build
        multimarkdown
        languagetool
        mujs
        brotli
        automake
        autoconf
        # bat
        bat-extras.batdiff
        bat-extras.batgrep
        bat-extras.batman
        bat-extras.batwatch
        bat-extras.prettybat
        gnutls
        openssl
        # pinentry
        pinentry-emacs
        # pinentry-qt
        pinentry_mac
        # feroxbuster # content discovery
        ffmpeg
        pandoc
        # goku
        nix
        nixd
        nixfmt
        nixpkgs-fmt
        nil # lang server for nix
        openssh
        parallel
        # terraform
        # vagrant
        pre-commit
        # espanso # build failed
        nix-update
        nix-doc
        gawk
        sd
        asdf-vm
        vmtouch
        # commitizen
        graphviz
        # perl534Packages.GitAutofixup # https://github.com/torbiak/git-autofixup
        git-extras
        git-autofixup
        git-absorb # https://github.com/tummychow/git-absorb
        gnumake
        cmake
        dtach
        # python39Packages.percol # build failed
        # docker-compose_2
        docker-slim
        # urlview
        tmux-mem-cpu-load

        redis
        # langs
        tree-sitter
        rustywind
        js-beautify
        stylelint
        # nodePackages.expo-cli
        # nodePackages.eslint
        typescript
        eslint_d
        markdownlint-cli2
        prettier
        nodemon
        serve
        surge-cli
        # nodePackages.neovim
        # nodePackages.web-ext
        textlint
        textlint-rule-write-good
        # php
        stylua
        # zls
        # gopls
        # golint
        sqls
        # gore # go repl
        # gomodifytags
        # gotests
        solc
        plantuml
        rustup
        # rust-analyzer
        (pkgs.ruby.withPackages (
          ps: with ps; [
            rufo
            solargraph
            rubocop
          ]
        ))

        # sbcl
        # asdf
        # lispPackages.asdf
        # lispPackages.quicklisp

        # ghc
        # guile
        # roswell
        clang-tools
        cmake-format
        html-tidy
        perl
        # openjdk

        lightpanda
        buildkite-agent
        rtk
        google-cloud-sdk
      ]
      # watchman's folly dependency does not build on nixpkgs 26.05 x86_64-darwin, and headless hosts run no watchman
      ++ pkgs.lib.optional (!config.my.headless) pkgs.watchman
      ++ [

        # lib
        zlib
        # libtool # https://github.com/WiseLibs/better-sqlite3/issues/243
        rlwrap
        readline
        llvm
        glib # libvterm
        # texinfo # cllision to pod2texi
        pkg-config
        # pcre
        # pcre2
        harfbuzz
        librsvg
        # openjpeg

        # not available
        # du
      ]
      # x86_64-darwin (mbpi) builds mitmproxy from source, and its twisted
      # dependency's test suite times out there
      ++ pkgs.lib.optionals (!pkgs.stdenv.hostPlatform.isx86_64) [ mitmproxy ]
      # gws follows nixpkgs-unstable, which dropped x86_64-darwin (26.11)
      ++ pkgs.lib.optionals (!pkgs.stdenv.hostPlatform.isx86_64) [
        inputs.gws.packages.${pkgs.stdenv.hostPlatform.system}.default
      ]
      # graalvm-built clojure tooling is unavailable on x86_64-darwin in nixpkgs 26.05
      ++ pkgs.lib.optionals (!pkgs.stdenv.hostPlatform.isx86_64) (with pkgs.masters; [ clj-kondo zprint cljfmt neil bbin jet ])
      ++ masters;
    etc = {
      home-manager.source = "${home-manager}";
      nixpkgs.source = "${nixpkgs}";
    };
    # list of acceptable shells in /etc/shells
    shells = with pkgs; [
      bash
      zsh
      "/bin/bash"
      "/bin/zsh"
    ];
    # systemPath = [ "/run/current-system/sw/bin" ];
  };

  fonts.packages = with pkgs; [
    jetbrains-mono
    nerd-fonts.jetbrains-mono
    nerd-fonts.hack
    nerd-fonts.fira-mono
    # nerd-fonts.inconsolata
    # nerd-fonts.iosevka
  ];
}
