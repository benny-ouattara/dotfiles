{
  description = "Darwin system flake";

  inputs = {
    nixpkgs.url = "github:NixOS/nixpkgs/nixpkgs-26.05-darwin";
    nixpkgs-legacy.url = "github:NixOS/nixpkgs/nixpkgs-25.11-darwin";
    # Only for sbcl: its build has been broken on Intel Macs since 2025-09, so
    # 26.05 refuses to evaluate it and 25.11 has no binary. 25.05 is the last
    # release with a prebuilt one.
    nixpkgs-sbcl.url = "github:NixOS/nixpkgs/nixpkgs-25.05-darwin";
    nix-darwin.url = "github:nix-darwin/nix-darwin/nix-darwin-26.05";
    nix-darwin.inputs.nixpkgs.follows = "nixpkgs";
    home-manager.url = "github:nix-community/home-manager/release-26.05";
    home-manager.inputs.nixpkgs.follows = "nixpkgs";
    homebrew.url = "github:zhaofengli-wip/nix-homebrew";
  };

  outputs =
    inputs@{
      self,
      nix-darwin,
      nixpkgs,
      nixpkgs-legacy,
      nixpkgs-sbcl,
      home-manager,
      homebrew,
      ...
    }:
    let
      system = "x86_64-darwin";
      legacy = import nixpkgs-legacy {
        inherit system;
        config.allowUnfree = true;
      };
    in
    {
      # $ darwin-rebuild build --flake .#kite
      darwinConfigurations."kite" = nix-darwin.lib.darwinSystem {
        inherit system;
        modules = [
          ./kite.nix
          ./brew.nix
          home-manager.darwinModules.home-manager
          {
            home-manager.useGlobalPkgs = true;
            home-manager.useUserPackages = true;
            home-manager.users.benouattara = import ./home.nix;
          }
          homebrew.darwinModules.nix-homebrew
          {
            nix-homebrew = {
              enable = true;
              user = "benouattara";
              autoMigrate = true;
            };
          }
        ];
        pkgs = import nixpkgs {
          inherit system;
          config.allowUnfree = true;
          overlays = [
            (import ./overlays/custom-scripts.nix { scriptsPath = ./scripts; })
            (final: prev: {
              babashka = legacy.babashka;
              sbcl = (import nixpkgs-sbcl { inherit system; }).sbcl;
              clj-kondo = legacy.clj-kondo;
              cljfmt = legacy.cljfmt;
            })
          ];
        };
      };

      # Expose the package set, including overlays, for convenience.
      # darwinPackages = self.darwinConfigurations."kite".pkgs;
    };
}
