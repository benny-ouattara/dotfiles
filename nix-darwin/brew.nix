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
      # 'zap' uninstalls anything not listed here—be careful!
      # Use 'uninstall' if you want to keep manual installs.
      # cleanup = "zap";
      cleanup = "uninstall";
    };

    taps = [
      "homebrew/bundle"
      "homebrew/services"
      "asmvik/formulae"
      "jimeh/emacs-builds"
      "clojure/tools"
      # "homebrew/cask-versions"
      # "homebrew/cask-fonts"
      # "flyteorg/tap"
      # "spotify/public"
      # "spotify/sptaps"
      # "spotify/mmptaps"
    ];

    brews = [
      "choose-gui"
      # Output-device picker on the sketchybar volume icon (right click).
      "switchaudio-osx"
      "asmvik/formulae/yabai"
      "btop"
      "dnstwist"
      "cloudflared"
      # "podman"
      # "reroutingcli"
      # "mmp"
    ];

    casks = [
      # Menu bar system monitor. Covers GPU, which btop cannot on this Intel
      # Mac -- btop's macOS GPU support is Apple Silicon only.
      "claude-code"
      "stats"
      "snapzy"
      "visualvm"
      "discord"
      "spotify"
      "vlc"
      "appcleaner"
      "utm"
      "maccy"
      "balenaetcher"
      "protonvpn"
      "syncthing-app"
      "kitty"
      "macfuse"
      "font-symbols-only-nerd-font"
      "sf-symbols"
      "wezterm"
      "monitorcontrol"
      "corretto@25"
      "tableplus"
      "background-music"
      "podman-desktop"
      "karabiner-elements"
      "emacs-app"
    ];

    extraConfig = ''
      cask "google-drive", args: { require_sha: false }
    '';
  };
}
