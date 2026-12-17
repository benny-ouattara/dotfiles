{ config, pkgs, ... }:
let
  home-dir = config.users.users.benouattara.home;
  log-dir = home-dir + "/.logs";
  sync-mail-job = pkgs.writeShellScript "sync-mail" ''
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
    ${builtins.readFile ./scripts/sync-mail.sh}
  '';
  watchdog-script = pkgs.writeShellScript "wm-watchdog" (builtins.readFile ./scripts/wm-watchdog.sh);
  # sha256 of /usr/local/bin/yabai, pinned in the sudoers rule below. The
  # Homebrew prefix is user-writable, so an unpinned NOPASSWD rule would let
  # any user process replace the binary and run it as root. After
  # `brew upgrade yabai`, refresh with `up yabai-hash` and rebuild.
  # CPU graph helper for sketchybar, started from sketchybarrc.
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

  # Touch ID for sudo, including inside tmux/zellij.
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
    pkgs.uv
    pkgs.tree-sitter
    pkgs.mqttx-cli
    pkgs.esptool
    pkgs.tio
    pkgs.platformio
    pkgs.gradle
    pkgs.pi-coding-agent
    pkgs.himalaya
    pkgs.sops
    pkgs.opencode
    pkgs.codex
    pkgs.gemini-cli
    pkgs.bruno
    pkgs.mitmproxy
    pkgs.lunar
    pkgs.hwatch
    pkgs.dust
    pkgs.xcp
    pkgs.procs
    pkgs.bottom
    pkgs.msmtp
    pkgs.emacs-lsp-booster
    pkgs.clojure-lsp
    pkgs.lima
    pkgs.awscli
    pkgs.jet
    pkgs.podman
    pkgs.podman-tui
    pkgs.podman-compose
    pkgs.wuzz
    pkgs.hexyl
    pkgs.broot
    pkgs.lazygit
    pkgs.glow
    pkgs.difftastic
    pkgs.bandwhich
    pkgs.zellij
    pkgs.watchexec
    pkgs.hyperfine
    pkgs.hey
    pkgs.restic
    pkgs.tokei
    pkgs.tldr
    pkgs.lnav
    pkgs.zoxide
    pkgs.eza
    pkgs.witr
    pkgs.bat
    pkgs.graphviz
    pkgs.nix-du
    pkgs.nix-tree
    pkgs.nix-diff
    pkgs.nix-index
    pkgs.nixfmt
    pkgs.sshfs
    pkgs.ollama
    pkgs.just
    pkgs.github-cli
    pkgs.babashka
    pkgs.bore-cli
    pkgs.mailcatcher
    pkgs.google-cloud-sdk
    pkgs.cmake
    pkgs.postgresql
    pkgs.scalafmt
    pkgs.foreman
    pkgs.yarn
    pkgs.ffmpeg
    pkgs.gnutls
    pkgs.mcron
    pkgs.afew
    pkgs.notmuch
    pkgs.stow
    pkgs.poppler
    pkgs.termshark
    pkgs.nmap
    pkgs.guile
    pkgs.micro
    pkgs.ammonite
    pkgs.automake
    pkgs.pkg-config
    pkgs.qemu
    pkgs.rlwrap
    pkgs.maven
    pkgs.pandoc
    pkgs.isync
    pkgs.overmind
    pkgs.metals
    pkgs.fastfetch
    pkgs.ranger
    pkgs.ansible
    pkgs.tmux
    pkgs.neovim
    pkgs.pass
    pkgs.portaudio
    pkgs.curl
    pkgs.git
    pkgs.gnupg
    pkgs.htop
    pkgs.jq
    pkgs.ripgrep
    pkgs.silver-searcher
    pkgs.fd
    pkgs.coreutils-full
    pkgs.clojure
    pkgs.clj-kondo
    pkgs.cljfmt
    (pkgs.leiningen.override { jdk = pkgs.jdk25; })
    pkgs.wireguard-tools
    pkgs.tree
    pkgs.tcpdump
    pkgs.mosh
    pkgs.m-cli
    pkgs.hydroxide
    pkgs.gcc
    pkgs.custom-scripts
    sketchybar-helper
    pkgs.fontconfig
    pkgs.inetutils
    pkgs.nodejs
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
      skhdConfig = builtins.readFile (
        pkgs.replaceVars ../skhd/skhdrc {
          # Add variables here if your skhdrc has @var@ placeholders
          # e.g., terminal = "${pkgs.kitty}/bin/kitty";
        }
      );
    };
  };
  launchd.user.agents.skhd.serviceConfig = {
    StandardErrorPath = log-dir + "/skhd.err.log";
    StandardOutPath = log-dir + "/skhd.out.log";
  };

  # We use Nix to generate the mcron configuration file
  environment.etc."mcron.d/jobs.guile".text = ''
    ;; Run mail sync every 5 minutes
    (job '(next-minute (range 0 60 5)) "${sync-mail-job}")

    ;; Heartbeat: Check WM services every 10 minutes
    (job '(next-minute (range 0 60 10)) "${watchdog-script}")
  '';

  launchd.user.agents.mcron = {
    serviceConfig = {
      RunAtLoad = true;
      StandardErrorPath = log-dir + "/mcron.err.log";
      StandardOutPath = log-dir + "/mcron.out.log";
    };
    # Point mcron to the directory we created in /etc
    command = "${pkgs.mcron}/bin/mcron /etc/mcron.d/jobs.guile";
  };

  # You should generally set this to the total number of logical cores in your system.
  # $ sysctl -n hw.ncpu
  nix.settings.max-jobs = 8;
  nix.settings.cores = 8;
}
