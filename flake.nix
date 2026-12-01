{
  description = "Advent of Code 2026 - Haskell Environment";

  inputs = {
    nixpkgs.url = "github:NixOS/nixpkgs/nixos-unstable";
    flake-utils.url = "github:numtide/flake-utils";
  };

  outputs = { self, nixpkgs, flake-utils }:
    flake-utils.lib.eachDefaultSystem (system:
      let
        pkgs = nixpkgs.legacyPackages.${system};
      in
      {
        devShells.default = pkgs.mkShell {
          buildInputs = with pkgs; [
            ghc
            cabal-install
            haskell-language-server
            ghcid
            git
          ];

          shellHook = ''
            echo "🎄 Advent of Code 2026 - Haskell Environment"
            echo "GHC:   $(ghc --numeric-version)"
            echo "Cabal: $(cabal --numeric-version)"
            echo ""
            echo "Quick Start:"
            echo "  cabal run aoc -- 1            # Run Day 1 on inputs/day01.txt"
            echo "  cabal run aoc -- 1 example    # Run Day 1 on inputs/day01.example.txt"
            echo "  cabal repl                    # GHCi with the project loaded"
            echo "  ghcid                         # Recompile + run '-- $>' comments on every save"
            echo ""
          '';
        };
      }
    );
}
