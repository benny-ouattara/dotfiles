{ scriptsPath }:
self: super: {
  custom-scripts = self.stdenv.mkDerivation {
    name = "custom-scripts";
    src = self.lib.cleanSource scriptsPath;

    # Only the commands. The *.sh files are not meant to be run directly:
    # kite.nix wraps backup.sh and sync-mail.sh with their environment, and
    # validate.sh is the git pre-commit hook.
    installPhase = ''
      mkdir -p $out/bin
      for f in *; do
        case "$f" in
          *.sh) ;;
          *) install -m 755 "$f" "$out/bin/$f" ;;
        esac
      done
    '';

    meta = {
      description = "Small commands for kite (up, nixrepl, mount-otter)";
      platforms = self.lib.platforms.darwin;
    };
  };
}
