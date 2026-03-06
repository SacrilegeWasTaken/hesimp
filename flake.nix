{
    description = "Haskell Simple Chess Engine";

    inputs = {
        nixpkgs.url = "github:NixOS/nixpkgs/nixpkgs-unstable";
        flake-utils.url = "github:numtide/flake-utils";
    };

    outputs = { self, nixpkgs, flake-utils }: flake-utils.lib.eachDefaultSystem (system:
        let
            pkgs = import nixpkgs { inherit system; };
        in
        {
            devShells.default = pkgs.mkShell {
                name = "hesimp-dev-shell";
                packages = with pkgs; [
                    ghc
                    cabal-install
                    SDL2
                    pkg-config
                    glew
                    freetype
                    haskellPackages.implicit-hie
                ];
                PKG_CONFIG_PATH = pkgs.lib.makeSearchPath "lib/pkgconfig" [
                  pkgs.freetype
                ];
                shellHook = ''
                    export PROJECT_ROOT=$(pwd)
                    # Use a stable temp dir so HLS/GHC do not fail when nix-shell temp is removed
                    export TMPDIR="/tmp"
                '';
            };
        }
    );

}