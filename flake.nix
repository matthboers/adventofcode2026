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

          # Declared on the devShell itself, as vscode-nix-devshell expects:
          # the shell turns the list into a space-separated vscodeExtensions
          # env var, and the JSON string into a vscodeSettings env var. Entries
          # mix Nix-built extensions with Marketplace IDs.
          vscodeExtensions = [
            pkgs.vscode-extensions.haskell.haskell
            "justusadam.language-haskell"
          ];

          vscodeSettings = builtins.toJSON {
            "haskell.manageHLS" = "PATH";
          };
        };
      }
    );
}
