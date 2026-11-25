# This file provides support for `nix build`.
# Using nix is optional.
# `cabal build` should work too, but requires `cabal` & `ghc` to be pre-installed.
{
  inputs.nixpkgs.url = "github:nixos/nixpkgs/26.05";
  inputs.flake-utils.url = "github:numtide/flake-utils";
  outputs = inputs: inputs.flake-utils.lib.eachDefaultSystem
    (system: let
        pkgs = inputs.nixpkgs.legacyPackages.${system};
        hpkgs = pkgs.haskell.packages.ghc9103;

        pkg = hpkgs.developPackage {root = ./.;};

        dev-shell = hpkgs.shellFor {
          packages = _: [pkg];
          nativeBuildInputs = [
              # For VSCode IDE integration
              hpkgs.haskell-language-server
              # For old-fashioned `cabal build`
              hpkgs.cabal-install
              hpkgs.ghc
              # For prettifying code
              hpkgs.fix-whitespace
            ];
          # Include an offline-usable `hoogle` command
          # pre-loaded with all the haskell dependencies
          withHoogle = true;
        };

      in {
        # Entry point for `nix build`, `nix shell`, and `nix run`
        packages.default = pkg;
        # Entry point for `nix develop`, provides haskell dev tools
        devShells.default = dev-shell;
      }
    );
}
