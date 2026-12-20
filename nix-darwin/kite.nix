{ config, pkgs, ... }:
let
  home-dir = config.users.users.benouattara.home;
  log-dir = home-dir + "/.logs";
  sync-mail = pkgs.writeShellScriptBin "sync-mail" ''
    export PATH="${
      pkgs.lib.makeBinPath [
        pkgs.pass
        pkgs.gnupg
        pkgs.isync
        pkgs.notmuch
        pkgs.afew
        pkgs.coreutils
        pkgs.gnugrep
      ]
    }:$PATH"
    export MAIL_LOG_DIR="${log-dir}"
    # notmuch finds ~/.config/notmuch/default/config on its own, but afew only
    # looks at $NOTMUCH_CONFIG or ~/.notmuch-config.
    export NOTMUCH_CONFIG="${home-dir}/.config/notmuch/default/config"
    ${builtins.readFile ./scripts/sync-mail.sh}
  '';
  marimo = pkgs.writeShellScriptBin "marimo" ''
    exec ${pkgs.uv}/bin/uvx --from "marimo[sql]==0.25.2" --with ruff marimo "$@"
  '';
  opencode = pkgs.writeShellScriptBin "opencode" ''
    if [ -z "''${OPENROUTER_API_KEY:-}" ]; then
      if key=$(${pkgs.pass}/bin/pass show api/openrouter 2>/dev/null); then
        export OPENROUTER_API_KEY="''${key%%$'\n'*}"
      else
        echo "opencode: no pass entry api/openrouter (pass insert api/openrouter)" >&2
      fi
    fi
    exec ${pkgs.opencode}/bin/opencode "$@"
  '';
  kite-backup = pkgs.writeShellScriptBin "kite-backup" ''
    export PATH="${
      pkgs.lib.makeBinPath [
        pkgs.restic
        pkgs.pass
        pkgs.gnupg
        pkgs.coreutils
        pkgs.findutils
      ]
    }:/usr/bin:/bin"
    ${builtins.readFile ./scripts/backup.sh}
  '';
  sketchybar-helper = pkgs.stdenv.mkDerivation {
    name = "sketchybar-helper";
    src = ../sketchybar/helper;
    buildPhase = "$CC -std=c99 -O3 helper.c -o sketchybar-helper";
    installPhase = "install -Dm755 sketchybar-helper $out/bin/sketchybar-helper";
  };
  yabai-sha256 = "372ad557a7c54a6199a78dcbcefe5b60fd0224e5c1f5139cfaed00dfdaa44501";
in
{
  # services.nix-daemon.enable = true;

  nixpkgs = {
    config = {
      allowUnfree = true;
      allowBroken = false;
      allowUnsupportedSystem = false;
    };
  };
  # nix.package = pkgs.nix;

  # Necessary for using flakes on this system.
  nix.settings.experimental-features = "nix-command flakes";

  # Runs as root, so it can prune the system profile (the old mcron job ran
  # as the user and could not).
  nix.gc = {
    automatic = true;
    interval = {
      Hour = 9;
      Minute = 0;
    };
    options = "--delete-older-than 14d";
  };
  nix.optimise.automatic = true;

  # Home Manager owns completion and the prompt (home.nix). The defaults here
  # add a second compinit in /etc/zshrc with a different fpath; the two then
  # invalidate each other's .zcompdump and rebuild it on every shell start
  # (~2.5s).
  programs.zsh = {
    enableCompletion = false;
    enableBashCompletion = false;
    promptInit = "";
  };

  # Touch ID for sudo, including inside zellij.
  security.pam.services.sudo_local = {
    touchIdAuth = true;
    reattach = true;
  };

  # Lets yabairc load the scripting addition without a password prompt.
  security.sudo.extraConfig = ''
    benouattara ALL=(root) NOPASSWD: sha256:${yabai-sha256} /usr/local/bin/yabai --load-sa
  '';

  # Used for backwards compatibility, please read the changelog before changing.
  # $ darwin-rebuild changelog
  system.stateVersion = 4;

  system.activationScripts.postActivation.text = ''
    printf "\033[36m"
    echo "Welcome to KITE (Gen $(readlink /nix/var/nix/profiles/system | cut -d- -f2))"
    printf "\033[0m"
  '';

  # The platform the configuration will be used on.
  nixpkgs.hostPlatform = "x86_64-darwin";

  # Set Git commit hash for darwin-version.
  # system.configurationRevision = self.rev or self.dirtyRev or null;

  networking.hostName = "kite";
  networking.computerName = "kite";

  # users
  users.users.benouattara = {
    name = "benouattara";
    home = "/Users/benouattara";
  };

  system.primaryUser = "benouattara";
  system = {
    defaults = {
      NSGlobalDomain = {
        AppleInterfaceStyle = "Dark";
        AppleKeyboardUIMode = 3;
        ApplePressAndHoldEnabled = false;
        InitialKeyRepeat = 7;
        KeyRepeat = 1;
        NSAutomaticCapitalizationEnabled = false;
        NSAutomaticDashSubstitutionEnabled = false;
        NSAutomaticPeriodSubstitutionEnabled = false;
        NSAutomaticQuoteSubstitutionEnabled = false;
        NSAutomaticSpellingCorrectionEnabled = false;
        NSNavPanelExpandedStateForSaveMode = true;
        NSNavPanelExpandedStateForSaveMode2 = true;
        NSWindowShouldDragOnGesture = true; # Commmand+Control+Click to drag windows
        _HIHideMenuBar = true;
      };

      CustomUserPreferences = {
        "com.apple.WindowManager" = {
          EnableStandardClickToShowDesktop = 0; # Disables the annoying "click wallpaper to reveal desktop"
        };
      };

      dock = {
        autohide = true;
        autohide-delay = 0.0;
        orientation = "bottom";
        showhidden = true;
        mineffect = "genie";
        launchanim = true;
        show-process-indicators = true;
        tilesize = 48;
        static-only = true;
        mru-spaces = false;
      };

      finder = {
        AppleShowAllExtensions = true;
        QuitMenuItem = true;
        FXEnableExtensionChangeWarning = false;
        CreateDesktop = false;
      };

      trackpad = {
        Clicking = true;
        TrackpadThreeFingerDrag = true;
      };
    };

    # Caps Lock is handled by Karabiner (control when held, escape when
    # tapped); see ../karabiner/karabiner.json.
  };

  environment.systemPackages = [
    # Core shell utilities
    pkgs.coreutils-full
    pkgs.curl
    pkgs.git
    pkgs.gnupg
    pkgs.jq
    pkgs.tree
    pkgs.rlwrap
    pkgs.inetutils
    pkgs.m-cli
    pkgs.darwin.trash # `trash`: move to the macOS Trash (ranger's dD)
    pkgs.fontconfig

    # Local packages: scripts/ and the sketchybar CPU helper
    pkgs.custom-scripts
    sketchybar-helper
    kite-backup
    sync-mail

    # Modern replacements for classic tools
    pkgs.bat
    pkgs.eza
    pkgs.fd
    pkgs.ripgrep
    pkgs.silver-searcher
    pkgs.dust
    pkgs.procs
    pkgs.xcp
    pkgs.zoxide
    pkgs.hexyl
    pkgs.hwatch
    pkgs.tldr

    # File managers and terminal multiplexer
    pkgs.broot
    pkgs.ranger
    pkgs.zellij

    # Editors and editor support (Emacs itself is a cask, see brew.nix)
    pkgs.neovim
    pkgs.micro
    pkgs.tree-sitter
    pkgs.emacs-lsp-booster
    pkgs.pyright
    pkgs.black
    pkgs.shfmt
    pkgs.shellcheck
    (pkgs.writeShellScriptBin "gls" ''exec ${pkgs.coreutils-full}/bin/ls "$@"'')

    # Git
    pkgs.github-cli
    pkgs.difftastic

    # System monitoring and inspection
    pkgs.bandwhich
    pkgs.witr
    pkgs.lnav

    # Task running, benchmarking and code stats.
    pkgs.just
    pkgs.hyperfine
    pkgs.tokei
    pkgs.mcron

    # Nix tooling
    pkgs.nix-du
    pkgs.nix-tree
    pkgs.nix-diff
    pkgs.nix-index
    pkgs.nixfmt
    pkgs.nil # Nix language server, used by nvim

    # Clojure
    pkgs.clojure
    (pkgs.leiningen.override { jdk = pkgs.jdk25; })
    pkgs.babashka
    pkgs.clj-kondo
    pkgs.cljfmt

    # Scala tooling (the JDK is the corretto cask)
    pkgs.metals
    pkgs.scalafmt
    pkgs.ammonite

    # Other languages
    pkgs.uv
    marimo
    pkgs.nodejs
    pkgs.guile
    pkgs.sbcl

    # Native build toolchain. Doom Emacs compiles vterm and pdf-tools against
    # these; no project needs them globally.
    pkgs.gcc
    pkgs.cmake
    pkgs.automake
    pkgs.pkg-config
    pkgs.portaudio
    pkgs.gnutls

    # Embedded and IoT (serial console, MQTT client)
    pkgs.tio
    pkgs.mqttx-cli

    # AI coding agents and local models (Claude Code is a cask)
    opencode # wrapper above: adds the API key from pass
    pkgs.codex
    pkgs.gemini-cli
    pkgs.pi-coding-agent
    pkgs.ollama

    # Containers (VMs run in UTM, see brew.nix)
    pkgs.podman
    pkgs.podman-tui

    # Cloud, secrets and backup (restic is driven by kite-backup, see scripts/backup.sh)
    pkgs.awscli
    pkgs.sops
    pkgs.pass
    pkgs.restic

    # HTTP and API testing (databases run in podman; TablePlus is the client)
    pkgs.bruno
    pkgs.wuzz
    pkgs.hey
    pkgs.mitmproxy

    # Networking, tunnels and remote mounts
    pkgs.nmap
    pkgs.termshark
    pkgs.sshfs
    pkgs.bore-cli

    # Mail: mbsync -> notmuch -> afew, sent with msmtp (see scripts/sync-mail.sh)
    pkgs.isync
    pkgs.notmuch
    pkgs.afew
    pkgs.msmtp
    pkgs.himalaya

    # Documents and media
    pkgs.pandoc
    pkgs.poppler
    pkgs.glow
    pkgs.graphviz
    pkgs.ffmpeg

    # Desktop
    pkgs.lunar
    pkgs.ghostty-bin
  ];

  fonts.packages = with pkgs; [
    nerd-fonts.iosevka
    nerd-fonts.iosevka-term
    # Per-space app icons in sketchybar (plugins/icon_map.sh maps to it).
    sketchybar-app-font
  ];

  services.sketchybar.enable = true;
  launchd.user.agents.sketchybar.serviceConfig = {
    StandardErrorPath = log-dir + "/sketchybar.err.log";
    StandardOutPath = log-dir + "/sketchybar.out.log";
  };
  services = {
    skhd = {
      enable = true;
      # Installed as /etc/skhdrc, which is what the service reads: edits to ../skhd/skhdrc take effect after a rebuild.
      skhdConfig = builtins.readFile ../skhd/skhdrc;
    };
  };
  launchd.user.agents.skhd = {
    # The default PATH spells the per-user profile with $HOME and $USER,
    # which launchd does not expand, so Home Manager's programs could not be
    # found from a key binding.
    path = pkgs.lib.mkForce [
      "/etc/profiles/per-user/${config.system.primaryUser}/bin"
      "/run/current-system/sw/bin"
      "/nix/var/nix/profiles/default/bin"
      "/usr/local/bin"
      "/usr/bin"
      "/bin"
      "/usr/sbin"
      "/sbin"
    ];
    serviceConfig = {
      StandardErrorPath = log-dir + "/skhd.err.log";
      StandardOutPath = log-dir + "/skhd.out.log";
    };
  };

  # We use Nix to generate the mcron configuration file
  environment.etc."mcron.d/jobs.guile".text = ''
    ;; Run mail sync every 5 minutes
    (job '(next-minute (range 0 60 5)) "${sync-mail}/bin/sync-mail")
  '';

  # Daily backup to otter at 18:00, so the snapshot holds that day's mail.
  launchd.user.agents.backup = {
    serviceConfig = {
      StartCalendarInterval = [
        {
          Hour = 18;
          Minute = 0;
        }
      ];
      ProcessType = "Background";
      LowPriorityIO = true;
      StandardErrorPath = log-dir + "/backup.err.log";
      StandardOutPath = log-dir + "/backup.out.log";
    };
    command = "${kite-backup}/bin/kite-backup";
  };

  launchd.user.agents.mcron = {
    serviceConfig = {
      RunAtLoad = true;
      StandardErrorPath = log-dir + "/mcron.err.log";
      StandardOutPath = log-dir + "/mcron.out.log";
    };
    command = "${pkgs.mcron}/bin/mcron /etc/mcron.d/jobs.guile";
  };

  # You should generally set this to the total number of logical cores in your system.
  # $ sysctl -n hw.ncpu
  nix.settings.max-jobs = 8;
  nix.settings.cores = 8;
}
