{ config, pkgs, ... }:
{
  environment.etc."homebrew/brew.env".text = ''
    HOMEBREW_NO_REQUIRE_TAP_TRUST=1
  '';

  homebrew = {
    enable = true;
    caskArgs.require_sha = true;
    onActivation = {
      autoUpdate = true;
      # Rebuilds only install missing packages; upgrade deliberately with
      # `brew upgrade [pkg]`.
      upgrade = false;
      # Removes brew packages not listed here. ("zap" would also delete their
      # settings and data.) App Store apps are not managed by brew and are
      # left alone.
      cleanup = "uninstall";
    };

    taps = [
      "homebrew/bundle"
      "homebrew/services"
      "asmvik/formulae"
      "jimeh/emacs-builds"
      "clojure/tools"
    ];

    brews = [
      # Window manager and desktop plumbing (yabai needs its own tap's build)
      "asmvik/formulae/yabai"
      "choose-gui"
      # Output-device picker on the sketchybar volume icon (right click).
      "switchaudio-osx"

      # System monitor (the Stats cask covers the menu bar)
      "btop"

      # Network and security
      "cloudflared"
      "dnstwist"
    ];

    casks = [
      # Terminals, editors and coding agents
      "kitty"
      "emacs-app"
      "claude-code"

      # Browser and launcher. Both were installed by hand before; brew bundle
      # adopts the existing apps rather than reinstalling them. Alfred is
      # pinned to 4, the licensed version.
      "brave-browser"
      "alfred@4"

      # Keyboard remapping
      "karabiner-elements"

      # Menu bar utilities
      # System monitor. Covers GPU, which btop cannot on this Intel Mac --
      # btop's macOS GPU support is Apple Silicon only.
      "stats"
      "maccy"
      "monitorcontrol"
      "background-music"
      "snapzy"

      # Development: JDK, profiler, database client, containers, VMs
      "corretto@25"
      "visualvm"
      "tableplus"
      "podman-desktop"
      "utm"

      # Fonts (sketchybar and kitty symbol maps)
      "font-symbols-only-nerd-font"
      "sf-symbols"

      # System utilities (macfuse is what sshfs mounts through)
      "macfuse"
      "appcleaner"
      "balenaetcher"

      # Sync and VPN
      "syncthing-app"
      "protonvpn"

      # Media and chat
      "spotify"
      "vlc"
      "discord"
    ];

    extraConfig = ''
      cask "google-drive", args: { require_sha: false }
    '';
  };
}
