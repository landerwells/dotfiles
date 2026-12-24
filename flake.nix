{
  description = "NixOS (epictetus, seneca) and macOS systems";

  inputs = {
    nixpkgs.url = "github:nixos/nixpkgs/nixos-unstable";
    agenix = {
      url = "github:ryantm/agenix";
      inputs.nixpkgs.follows = "nixpkgs";
    };
    disko = {
      url = "github:nix-community/disko";
      inputs.nixpkgs.follows = "nixpkgs";
    };
    rex = {
      url = "https://pkgs.superlogical.com/rex/nix/snapshot.tar.gz";
      inputs.nixpkgs.follows = "nixpkgs";
    };
    apple-fonts = {
      url = "github:Lyndeno/apple-fonts.nix";
      inputs.nixpkgs.follows = "nixpkgs";
    };
    darwin = {
      url = "github:nix-darwin/nix-darwin/master";
      inputs.nixpkgs.follows = "nixpkgs";
    };
    nix-homebrew.url = "github:zhaofengli-wip/nix-homebrew";
    homebrew-core = {
      url = "github:homebrew/homebrew-core";
      flake = false;
    };
    homebrew-cask = {
      url = "github:homebrew/homebrew-cask";
      flake = false;
    };
    homebrew-nikitabobko-tap = {
      url = "github:nikitabobko/homebrew-tap";
      flake = false;
    };
  };

  outputs = {
    self,
    nixpkgs,
    darwin,
    ...
  } @ inputs: let
    specialArgs = {
      inherit inputs;
      user = "landerwells";
    };
    # `nixos-version --configuration-revision` / `darwin-version` show the
    # commit each generation was built from.
    revision = {system.configurationRevision = self.rev or self.dirtyRev or null;};
    forAllSystems = nixpkgs.lib.genAttrs ["x86_64-linux" "aarch64-darwin"];
  in {
    # make switch (see Makefile)
    nixosConfigurations.epictetus = nixpkgs.lib.nixosSystem {
      inherit specialArgs;
      modules = [./hosts/epictetus revision];
    };

    # From epictetus: make install IP=<ip> once, then make deploy
    nixosConfigurations.seneca = nixpkgs.lib.nixosSystem {
      inherit specialArgs;
      modules = [./hosts/seneca revision];
    };

    # make switch
    darwinConfigurations.macbook = darwin.lib.darwinSystem {
      inherit specialArgs;
      modules = [./hosts/macbook revision];
    };

    formatter = forAllSystems (system: nixpkgs.legacyPackages.${system}.alejandra);

    # nix flake check
    checks = forAllSystems (system: let
      pkgs = nixpkgs.legacyPackages.${system};
      lint = name: pkg: cmd:
        pkgs.runCommand name {nativeBuildInputs = [pkg];} ''
          cd ${self}
          ${cmd}
          touch $out
        '';
    in {
      format = lint "format" pkgs.alejandra "alejandra --check .";
      statix = lint "statix" pkgs.statix "statix check .";
      deadnix = lint "deadnix" pkgs.deadnix "deadnix --fail .";
    });

    devShells = forAllSystems (system: {
      default = with nixpkgs.legacyPackages.${system};
        mkShell {packages = [git nixd alejandra];};
    });
  };
}
