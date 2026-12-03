{
  description = "Advent of Code 2026 solutions in Haskell";

  inputs = {
    nixpkgs.url = "github:NixOS/nixpkgs/nixos-unstable";
    flake-utils.url = "github:numtide/flake-utils";
  };

  outputs =
    {
      self,
      nixpkgs,
      flake-utils,
    }:
    flake-utils.lib.eachDefaultSystem (
      system:
      let
        pkgs = nixpkgs.legacyPackages.${system};
        hpkgs = pkgs.haskellPackages;
        pkg = hpkgs.callCabal2nix "adventofcode2026" ./. { };
      in
      {
        packages.default = pkg;

        devShells.default = hpkgs.shellFor {
          packages = _: [ pkg ];
          buildInputs = with pkgs; [
            cabal-install
            ghc
            haskell-language-server
          ];
          withHoogle = true;
        };
      }
    );
}
