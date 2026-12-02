{
  config,
  lib,
  pkgs,
  inputs,
  ...
}:

let
  envExtra = ''
    if [[ $TERM != "dumb" && -z $INSIDE_EMACS ]]; then
      . ${pkgs.asdf-vm}/etc/profile.d/asdf-prepare.sh
      . $HOME/.asdf/plugins/java/set-java-home.zsh

      if ! typeset -f _asdf > /dev/null; then
        fpath=(${pkgs.asdf-vm}/share/zsh/site-functions $fpath)
      fi
    fi
    export PNPM_HOME="$HOME/.local/share/pnpm"
    # Pick curses pinentry over the GUI one for anything run over SSH. Set here
    # in .zshenv, not .zshrc, so non-interactive remote commands
    # (ssh host 'gpg -d ...') get it too — they never source .zshrc.
    if [[ -n "$SSH_CONNECTION" ]]; then
      export PINENTRY_USER_DATA="USE_CURSES=1"
    fi
  '';
  zshProfileExtra = ''
    fpath=($HOME/.zfunc $fpath)
    autoload -Uz $fpath[1]/*
    ${lib.optionalString pkgs.stdenvNoCC.isLinux "[[ -e /etc/profile ]] && source /etc/profile"}
    [[ ! -f ~/Dropbox/sync/sync.zsh ]] || source ~/Dropbox/sync/sync.zsh
    # eval "$(${pkgs.masters.mise}/bin/mise activate zsh)"
  '';
  bashProfileExtra = ''
    ${lib.optionalString pkgs.stdenvNoCC.isLinux "[[ -e /etc/profile ]] && source /etc/profile"}
    if [[ $TERM != "dumb" && -z $INSIDE_EMACS ]]; then
      . ${pkgs.asdf-vm}/etc/profile.d/asdf-prepare.sh
      export JAVA_HOME=$(asdf where java)
    fi
    export PNPM_HOME="$HOME/.local/share/pnpm"
    # eval "$(${pkgs.masters.mise}/bin/mise activate bash)"
  '';
  functions = builtins.readFile ./functions.sh;
  aliases = lib.mkIf pkgs.stdenvNoCC.isDarwin ({
    duct = "clojure -M:duct";
    ductt = "clojure -M:duct:test --test";
    ductr = "clojure -M:duct --nrepl --cider";
    # darwin specific aliases
    ibrew = "arch -x86_64 brew";
    abrew = "arch -arm64 brew";
    caski = "brew install --cask";
    caskr = "brew reinstall --cask";
    casko = "brew outdated --cask";
    casku = "brew upgrade --cask";
    rm = "trash";
    rmm = "rm -rf";
    d = "cd ~/Downloads/";
    # wo = "cd ~/workspace/office";
    # wt = "cd ~/workspace/third";
    # wh = "cd ~/workspace/home";
    o = "open";
    p2 = "percol";
    cleanup = "find . -type f -name '*.DS_Store' -ls -delete";
    reload = "exec $SHELL -l";
    rreload = "trash ~/.cache/prezto/zcompdump || true && exec $SHELL -l";
    # cd = "z"; # moved to initContent/initExtra, conditional on not being in Claude Code
    j = "z";

    l = "eza -al";
    # ls = "eza -a";
    lsa = "eza -abghl --git --color=automatic";
    lsd = "eza -l --color=automatic | grep --color=never '^d'";
    lst = "eza --sort=created --time=created --long --all -r | sed 15q";
    p = "pnpm";
    pi = "pnpm i";
    pga = "pnpm i -g";
    px = "pnpx";
    b = "bun";
    bi = "bun i";
    bga = "bun i -g";
    bx = "bunx";
    br = "bun run";
    y = "yarn";
    yi = "yarn init";
    ya = "yarn add";
    yad = "yarn add --dev";
    ystnc = "yarn start --reset-cache";
    yga = "yarn global add";
    yu = "yarn upgrade";
    yui = "yarn upgrade-interactive";
    yv = "yarn version";
    yvc = "yarn version check";
    yvi = "yarn version check --interactive";
    yst = "yarn start";
    yd = "yarn dev";
    yx = "yarn remove";
    yw = "yarn workspace";
    mpva = "mpv --no-video";
    mpvv = "mpv --no-audio";
    # curl = "curlie";
    # curl = "httpie";

    gfc1 = "git clone --depth 1";
    gfc2m = "git clone --shallow-since='2 months ago'";

    brewh = "brew home";
    brewss = "brew services start";
    brewsl = "brew services list";
    brewsr = "brew services restart";
    brewsx = "brew services stop";
    e = "~/local/bin/em";
    # man = "nocorrect /etc/profiles/per-user/${config.user.name}/bin/man";
    # man = "nocorrect ${pkgs.man}/bin/man";
  } // lib.optionalAttrs (config.home.username != "holybasil") {
    ssh = "kitty +kitten ssh";
  });
in
{
  imports = [ ./prezto.nix ];
  programs.bash.enable = true;
  programs.bash.shellAliases = aliases;
  programs.bash.initExtra = ''
    # alias cd to zoxide only outside Claude Code and zgh sessions (zgh's command guard reads a literal cd)
    [[ -z "$CLAUDECODE" && -z "$ZGH_SESSION_ID" ]] && alias cd=z
    ${functions}
    # eat
    [ -n "$EAT_SHELL_INTEGRATION_DIR" ] && \
      source "$EAT_SHELL_INTEGRATION_DIR/bash"
  '';
  programs.bash.profileExtra = bashProfileExtra;
  programs.zsh =
    let
      mkZshPlugin =
        {
          pkg,
          file ? "${pkg.pname}.plugin.zsh",
        }:
        rec {
          name = pkg.pname;
          src = pkg.src;
          inherit file;
        };
    in
    {
      enable = true;
      autocd = true;
      enableCompletion = true;
      dotDir = config.home.homeDirectory;
      autosuggestion = {
        enable = true;
      };
      # enableSyntaxHighlighting = true;
      shellGlobalAliases = {
        UUID = "$(uuidgen | tr -d \\n)";
        G = "| grep";
      };
      dirHashes = {
        home = "$HOME";
        docs = "$HOME/Documents";
        vids = "$HOME/Videos";
        dl = "$HOME/Downloads";
      };
      localVariables = {
        LANG = "en_US.UTF-8";
        # GPG_TTY is set dynamically in initContent below
        DEFAULT_USER = "${config.home.username}";
        CLICOLOR = 1;
        EDITOR = "emacsclient";
        VISUAL = "emacsclient";
        LS_COLORS = "ExFxBxDxCxegedabagacad";
        TERM = "xterm-256color";
      };
      shellAliases = aliases;
      initContent = ''
        # alias cd to zoxide only outside Claude Code and zgh sessions (zgh's command guard reads a literal cd)
        [[ -z "$CLAUDECODE" && -z "$ZGH_SESSION_ID" ]] && alias cd=z

        # GPG TTY — must use current tty, not a hardcoded path
        export GPG_TTY=$(tty)

        # When SSH'd in without a display, tell gpg-agent to use curses pinentry
        if [[ -n "$SSH_CONNECTION" ]]; then
          # PINENTRY_USER_DATA itself is exported from .zshenv, so it also
          # covers non-interactive remote commands.
          # Tell running gpg-agent to use this TTY for pinentry.
          # PINENTRY_USER_DATA only works for gpg CLI calls (passed via Assuan),
          # but SSH-via-gpg-agent doesn't pass it — updatestartuptty makes
          # gpg-agent use the current TTY/PINENTRY_USER_DATA for all operations.
          # timeout: gpg-connect-agent has no read timeout of its own. The
          # identical call in nix-darwin's extraInit already ran unbounded from
          # /etc/zshenv, so this only bounds the repeat we add here.
          ${pkgs.coreutils}/bin/timeout 5 gpg-connect-agent updatestartuptty /bye >/dev/null 2>&1
        fi

        # Load ssh passphrases stored in the macOS login keychain. Nix's ssh
        # doesn't support UseKeychain, so Apple's ssh-add is the only path to a
        # passphrase that survives reboot. Login shells only, to keep it cheap.
        # One-time per key: /usr/bin/ssh-add --apple-use-keychain ~/.ssh/id_0g
        if [[ -o login && -z "$SSH_CONNECTION" && -x /usr/bin/ssh-add ]]; then
          /usr/bin/ssh-add --apple-load-keychain -q 2>/dev/null
        fi

        # initExtraBeforeCompInit
        fpath+=/nix/var/nix/profiles/system/sw/share/zsh/site-functions
        fpath+=/nix/var/nix/profiles/system/sw/share/zsh/$ZSH_VERSION/functions
        fpath+=/nix/var/nix/profiles/system/sw/share/zsh/vendor-completions

        ### TRAMP
        # Stop TRAMP (in Emacs) from hanging or term/shell from echoing back commands
        if [[ $TERM == dumb || -n $INSIDE_EMACS ]]; then
          unsetopt zle prompt_cr prompt_subst
          whence -w precmd >/dev/null && unfunction precmd
          whence -w preexec >/dev/null && unfunction preexec
          PS1='$ '
        else
          # init extra - only run these in interactive shells, not TRAMP
          eval "$(${pkgs.atuin}/bin/atuin init zsh)"
        fi

        ${functions}
        ${lib.optionalString pkgs.stdenvNoCC.isDarwin ''
          # if [[ -d /opt/homebrew ]]; then
          #   eval "$(/opt/homebrew/bin/brew shellenv)"
          # fi
        ''}
        unset RPS1
        [[ ! -f ~/.local.zsh ]] || source ~/.local.zsh
        [[ ! -f $HOME/.config/cf/completions/_cf.zsh ]] || source $HOME/.config/cf/completions/_cf.zsh

        # eat
        [ -n "$EAT_SHELL_INTEGRATION_DIR" ] && \
          source "$EAT_SHELL_INTEGRATION_DIR/zsh"

        HOMEBREW_COMMAND_NOT_FOUND_HANDLER="$(brew --repository)/Library/Homebrew/command-not-found/handler.sh"
        if [ -f "$HOMEBREW_COMMAND_NOT_FOUND_HANDLER" ]; then
          source "$HOMEBREW_COMMAND_NOT_FOUND_HANDLER";
        fi


      '';
      loginExtra = ''
        # https://github.com/alacritty/alacritty/issues/2950
        # disable alacritty icon bouncing
        if [[ $TERM != "dumb" && -z $INSIDE_EMACS ]]; then
          printf "\e[?1042l"
        fi
      '';
      envExtra = envExtra;
      profileExtra = zshProfileExtra;
      plugins = [
        # {
        #   name = "zsh-fzf-tab";
        #   src = "${pkgs.zsh-fzf-tab}/share/fzf-tab";
        #   file = "fzf-tab.plugin.zsh";
        # }
        {
          name = "zsh-autoquoter";
          src = inputs.zsh-autoquoter;
          file = "zsh-autoquoter.zsh";
        }
        {
          name = "fast-syntax-highlighting";
          file = "fast-syntax-highlighting.plugin.zsh";
          src = "${pkgs.zsh-fast-syntax-highlighting}/share/zsh/site-functions";
        }
        {
          name = "alias-tips";
          src = inputs.zsh-alias-tips;
        }
      ];
      oh-my-zsh = {
        enable = false;
        plugins = [
          "direnv"
          "aliases"
          "emacs"
          "yarn"
          "globalias"
          "take"
        ];
      };
    };
}
