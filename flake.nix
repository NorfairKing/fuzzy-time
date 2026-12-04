{
  description = "fuzzy-time";
  inputs = {
    nixpkgs.url = "github:NixOS/nixpkgs?ref=nixos-26.11";
    nixpkgs-26_05.url = "github:NixOS/nixpkgs?ref=nixos-26.05";
    nixpkgs-25_11.url = "github:NixOS/nixpkgs?ref=nixos-25.11";
    pre-commit-hooks.url = "github:cachix/pre-commit-hooks.nix";
    validity.url = "github:NorfairKing/validity";
    validity.flake = false;
    release-to-hackage.url = "github:NorfairKing/release-to-hackage";
  };

  outputs =
    { self
    , nixpkgs
    , nixpkgs-26_05
    , nixpkgs-25_11
    , validity
    , pre-commit-hooks
    , release-to-hackage
    }:
    let
      system = "x86_64-linux";
      pkgs = import nixpkgs { inherit system; };
      haskellPackagesFor = nixpkgs: (import nixpkgs { inherit system; }).haskellPackages.extend (
        pkgs.lib.composeManyExtensions [
          (pkgs.callPackage (validity + "/nix/overrides.nix") { })
          self.overrides.${system}
        ]
      );
      haskellPackages = haskellPackagesFor nixpkgs;
    in
    {
      overrides.${system} = pkgs.callPackage ./nix/overrides.nix { };
      overlays.${system} = import ./nix/overlay.nix;
      packages.${system} = haskellPackages.fuzzyTimePackages // {
        release-to-hackage = release-to-hackage.lib.${system}.makeHackageRelease {
          packages = haskellPackages.fuzzyTimePackages;
        };
      };
      checks.${system} =
        let
          backwardCompatibilityCheckFor = nixpkgs: (haskellPackagesFor nixpkgs).fuzzyTimeRelease;
          allNixpkgs = {
            inherit
              nixpkgs-26_05
              nixpkgs-25_11;
          };
          backwardCompatibilityChecks = pkgs.lib.mapAttrs (_: nixpkgs: backwardCompatibilityCheckFor nixpkgs) allNixpkgs;
        in
        backwardCompatibilityChecks // {
          pre-commit = pre-commit-hooks.lib.${system}.run {
            src = ./.;
            hooks = {
              hlint.enable = true;
              hpack.enable = true;
              ormolu.enable = true;
              nixpkgs-fmt.enable = true;
              nixpkgs-fmt.excludes = [ ".*/default.nix" ];
              cabal2nix.enable = true;
            };
          };
        };
      devShells.${system}.default = haskellPackages.shellFor {
        name = "fuzzy-time-shell";
        packages = p: builtins.attrValues p.fuzzyTimePackages;
        withHoogle = true;
        doBenchmark = true;
        buildInputs = with pkgs; [
          zlib
          cabal-install
        ] ++ self.checks.${system}.pre-commit.enabledPackages;
        shellHook = self.checks.${system}.pre-commit.shellHook;
      };
    };
}
