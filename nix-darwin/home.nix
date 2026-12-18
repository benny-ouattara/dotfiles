{
  config,
  pkgs,
  lib,
  ...
}:
{
  # Home Manager needs a bit of information about you and the
  # paths it should manage.
  home.username = "benouattara";
  home.homeDirectory = "/Users/benouattara";

  # This value determines the Home Manager release that your
  # configuration is compatible with. This helps avoid breakage
  # when a new Home Manager release introduces backwards
  # incompatible changes.
  #
  # You can update Home Manager without changing this value. See
  # the Home Manager release notes for a list of state version
  # changes in each release.
  home.stateVersion = "23.11";

  home.sessionVariables = {
    # For afew, which does not know notmuch's default config location.
    NOTMUCH_CONFIG = "${config.xdg.configHome}/notmuch/default/config";
    EDITOR = "nvim";
    VISUAL = "nvim";
    # The models run on otter; this makes the local `ollama` a client for it.
    OLLAMA_HOST = "http://otter:11434";
  };

  home.sessionPath = [
    "$HOME/.local/bin"
    "$HOME/.emacs.d/bin"
  ];

  # Let Home Manager install and manage itself.
  programs.home-manager.enable = true;

  home = {
    file.".curlrc".text = ''
      capath=${pkgs.cacert}/etc/ssl/certs/
      cacert=${pkgs.cacert}/etc/ssl/certs/ca-bundle.crt
    '';
  };

  programs.aichat = {
    enable = true;
    settings = {
      # Models must exist on otter's Ollama server (`ollama list`).
      model = "ollama:qwen3.5:9b-16k";
      clients = [
        {
          type = "openai-compatible";
          name = "ollama";
          api_base = "http://otter:11434/v1";
          # qwen3.5 reasons before answering unless told not to: ~1 s instead
          # of ~12 s for a one-line answer on otter's CPU. Use `think` when
          # reasoning is wanted.
          patch.chat_completions."qwen3\\.5:.*".body.reasoning_effort = "none";
          # otter loads a model with a 4096-token context unless its Modelfile
          # says otherwise, and drops the start of anything longer without
          # saying so; the OpenAI endpoint cannot ask for more per request.
          # max_input_tokens makes aichat refuse such a prompt instead. The
          # -16k model is built from ollama/ in this repo (`up models`); give
          # another model the same treatment before raising its limit here.
          models =
            map
              (m: {
                name = m.name;
                max_input_tokens = m.limit or 3500;
              })
              [
                {
                  name = "qwen3.5:9b-16k"; # ask: fast general answers
                  limit = 15000;
                }
                { name = "deepseek-r1:14b"; } # think: reasoning
                { name = "qwen2.5-coder:14b"; } # code
                { name = "gemma3:12b"; }
                { name = "gpt-oss:20b"; }
              ];
        }
      ];
    };
  };

  programs.direnv = {
    enable = true;
    enableZshIntegration = true;
    nix-direnv.enable = true;
  };

  programs.atuin = {
    enable = true;
    enableZshIntegration = true;
    # Ctrl-R only; leave the up arrow as plain history.
    flags = [ "--disable-up-arrow" ];
  };

  programs.bash = {
    enable = true;
  };

  programs.git = {
    enable = true;

    signing.format = null;

    settings = {
      user = {
        name = "Ben";
        email = "ben.abubakar@proton.me";
      };
      alias = {
        amend = "commit --amend -C HEAD";
        b = "branch --color -v";
        ca = "commit --amend";
        co = "checkout";
        cp = "cherry-pick";
        dc = "diff --cached";
        dh = "diff HEAD";
        ds = "diff --staged";
        dft = "difftool";
        undo = "reset --soft HEAD^";
        w = "status -sb";
        l =
          "log --graph --pretty=format:'%Cred%h%Creset"
          + " —%Cblue%d%Creset %s %Cgreen(%cr)%Creset'"
          + " --abbrev-commit --date=relative --show-notes=*";
      };

      init.defaultBranch = "master";
      commit.verbose = true;
      diff.algorithm = "histogram";
      tag.sort = "version:refname";
      help.autocorrect = "prompt";
      pull.rebase = true;
      push.autoSetupRemote = true;
      fetch.prune = true;
      rebase.autoStash = true;
      rebase.autoSquash = true;
      rebase.updateRefs = true;
      rerere.enabled = true;
      merge.conflictStyle = "zdiff3";
      branch.sort = "-committerdate";

      # `git dft` shows a structural diff; plain `git diff` is unchanged.
      diff.tool = "difftastic";
      difftool.prompt = false;
      difftool.difftastic.cmd = "${pkgs.difftastic}/bin/difft \"$LOCAL\" \"$REMOTE\"";
      pager.difftool = true;
    };

    # Pick the ssh key from the remote, not from where the repo is cloned.
    includes = [
      {
        condition = "hasconfig:remote.*.url:git@github.com:benny-ouattara/**";
        path = "~/.config/git/dotfiles.gitconfig";
      }
      {
        condition = "hasconfig:remote.*.url:git@github.com:jazafund/**";
        path = "~/.config/git/jazafund.gitconfig";
      }
    ];

    # Names without a slash match at any depth, case-insensitively on macOS.
    ignores = [
      "*.elc"
      ".clean"
      ".direnv"
      ".DS_Store"
      ".env"
      ".env.*"
      "!.env.example"
      "!.env.sample"
      "!.env.template"
      "node_modules/"
      "/TAGS"
      "/tags"
      "/result"
      "/result-*"
    ];
  };

  programs.fzf = {
    enable = true;
    defaultCommand = "${pkgs.fd}/bin/fd --hidden --follow --exclude .git";
    defaultOptions = [
      "--height 40%"
      "--layout=reverse"
      "--border"
      "--bind 'ctrl-n:down,ctrl-p:up,ctrl-d:preview-half-page-down,ctrl-u:preview-half-page-up'"
    ];

    fileWidgetCommand = "${pkgs.fd}/bin/fd --hidden --follow --exclude .git --type f";
    fileWidgetOptions = [
      "--preview 'bat --color=always --style=numbers --line-range=:500 {}'"
    ];

    changeDirWidgetCommand = "${pkgs.fd}/bin/fd --hidden --follow --exclude .git --type d";
    changeDirWidgetOptions = [
      "--preview 'eza --tree --level 2 --color=always {} | head -200'"
    ];

    historyWidgetOptions = [
      "--exact"
      "--no-preview"
    ];
  };

  programs.nix-index = {
    enable = true;
    enableZshIntegration = true;
  };

  programs.starship = {
    enable = true;
    enableZshIntegration = true;
  };

  programs.zoxide = {
    enable = true;
    enableZshIntegration = true;
    options = [
      "--cmd j" # This lets you use 'j' instead of 'z' if you prefer
      "--hook prompt"
    ];
  };

  programs.zsh = {
    enable = true;
    enableCompletion = true;
    # The only compinit call; a second one in initContent used to rebuild
    # .zcompdump on every startup (~2.8s per shell).
    # The dump is per zsh version: the login shell is macOS's /bin/zsh while
    # `zsh` on PATH is the Nix build, and a shared dump is rebuilt every time
    # the other version starts.
    completionInit = "autoload -U compinit && compinit -i -d \"\$ZDOTDIR/.zcompdump-\$ZSH_VERSION\"";
    autosuggestion.enable = true;
    syntaxHighlighting.enable = true;
    dotDir = "${config.xdg.configHome}/zsh";

    history = {
      # Equal on purpose: zsh can only save what it holds in memory, so a
      # larger `save` than `size` has no effect.
      size = 500000;
      save = 500000;
      path = "${config.xdg.configHome}/zsh/history";
      ignoreAllDups = true;
      ignoreSpace = true;
      extended = true;
      share = true;
    };

    sessionVariables = {
      ALTERNATE_EDITOR = "${pkgs.vim}/bin/vi";
      LC_CTYPE = "en_US.UTF-8";
      LESS = "-FRSXM";
      WORDCHARS = "";
    };

    shellAliases = {
      r = "ranger";
      # ssh that installs kitty's terminfo on the remote first, so
      # TERM=xterm-kitty works there. Plain `ssh` is left alone for the
      # tunnel/ControlMaster aliases below and for scripts.
      kssh = "kitten ssh";
      # Reuse one session instead of leaving a randomly named one per launch.
      zj = "zellij attach -c main";
      cat = "bat";
      tree = "eza --tree";
      ask = "aichat";
      think = "aichat --model ollama:deepseek-r1:14b";
      code = "aichat --model ollama:qwen2.5-coder:14b";
      reload = "exec $SHELL -l";
      z = "__zoxide_zi";
      ls = "eza";
      zstats = "zoxide query -l"; # See your most visited paths
      otter-on = "ssh -M -S ~/.ssh/master-ben@otter:22 -fN otter";
      otter-off = "ssh -S ~/.ssh/master-ben@otter:22 -O exit otter";
      guile = "${pkgs.rlwrap}/bin/rlwrap guile";
      info = "info --vi-keys";
      oc-on = "ssh -f oc-tunnel";
      oc-off = "pkill -f oc-tunnel";
      oc-dash = "ssh -f oc-tunnel && open http://localhost:18789";
    };

    initContent = lib.mkMerge [
      (lib.mkBefore ''
        export NIX_SSL_CERT_FILE=/etc/ssl/certs/ca-certificates.crt
      '')

      # Default order, so this runs after the fzf integration has defined
      # the widgets.
      ''
        # Home Manager points HELPDIR at its own zsh build, which has no help
        # for the version macOS ships as the login shell. Prefer the running
        # shell's own help files when they exist (used by run-help).
        [[ -d /usr/share/zsh/$ZSH_VERSION/help ]] && HELPDIR=/usr/share/zsh/$ZSH_VERSION/help

        # Re-bind the widgets to available Ctrl keys
        # Ctrl-F: Find Files (Replacing Ctrl-T)
        # Ctrl-G: Get History (Replacing Ctrl-R)
        # Ctrl-B: Browse/CD (Replacing Alt-C)

        bindkey '^F' fzf-file-widget      # Ctrl + F
        bindkey '^G' fzf-history-widget   # Ctrl + G
        bindkey '^B' fzf-cd-widget        # Ctrl + B

        # broot's shell function (from `broot --print-shell-function zsh`): runs
        # broot and evaluates the command it hands back, which is how Alt+Enter
        # can cd the shell.
        function br {
          local cmd cmd_file code
          cmd_file=$(mktemp)
          if broot --outcmd "$cmd_file" "$@"; then
            cmd=$(<"$cmd_file")
            command rm -f "$cmd_file"
            eval "$cmd"
          else
            code=$?
            command rm -f "$cmd_file"
            return "$code"
          fi
        }

        # Ctrl+X Ctrl+B: pick a directory in broot, Alt+Enter to cd into it.
        # Not bare Ctrl+X: that is a prefix key (^X^E, ^Xu, ...), so zsh would
        # wait out KEYTIMEOUT before firing.
        function _broot_widget() {
          br --only-folders --no-sizes < $TTY
          zle reset-prompt
        }
        zle -N _broot_widget
        bindkey '^X^B' _broot_widget

        # Ctrl+X Ctrl+A: replace a description typed on the command line with
        # the shell command for it (aichat -e). Nothing runs until Enter.
        function _aichat_widget() {
          [[ -n "$BUFFER" ]] || return
          local description=$BUFFER command
          BUFFER+=" ⌛"
          zle -I && zle redisplay
          if command=$(aichat -e "$description" 2>/dev/null) && [[ -n "$command" ]]; then
            BUFFER=$command
          else
            BUFFER=$description
          fi
          zle end-of-line
        }
        zle -N _aichat_widget
        bindkey '^X^A' _aichat_widget
      ''
    ];
  };

  programs.ssh = {
    enable = true;
    enableDefaultConfig = false;

    # Upstream ssh_config directive names; `matchBlocks` and its camelCase
    # options are deprecated in favour of this freeform `settings` attrset.
    settings = {
      "*" = {
        HashKnownHosts = true;
        ServerAliveInterval = 60;

        UseKeychain = "no";
        AddKeysToAgent = "no";
      };

      "github.com" = {
        ControlMaster = "no";
      };

      "otter" = {
        User = "ben";
        # Only here: a forwarded agent can be used by root on the remote, so
        # it is not enabled for dev/ops/prod.
        ForwardAgent = true;
        Compression = true;
        ServerAliveInterval = 15;
        ServerAliveCountMax = 3;
      };

      "dev" = {
        User = "root";
        Compression = true;
        ControlMaster = "no";
      };

      "ops" = {
        User = "root";
        Compression = true;
        ControlMaster = "no";
      };

      "prod" = {
        User = "root";
        Compression = true;
        ControlMaster = "no";
      };

      "oc-tunnel" = {
        HostName = "otter";
        User = "ben";
        ControlMaster = "auto";
        ControlPath = "~/.ssh/master-%r@%h:%p";
        ControlPersist = "yes";
        LocalForward = [
          {
            bind.port = 18789;
            host.address = "127.0.0.1";
            host.port = 18789;
          }
        ];
        RequestTTY = "no";
        RemoteCommand = "/run/current-system/profile/bin/sleep infinity";
      };
    };
  };

  # services.ollama = {
  #   enable = true;
  # };

  xdg = {
    enable = true;
    cacheHome = "${config.home.homeDirectory}/.cache";
  };
}
