{
    description = "Haskell Simple Chess Engine";

    inputs = {
        nixpkgs.url = "github:NixOS/nixpkgs/nixpkgs-unstable";
        flake-utils.url = "github:numtide/flake-utils";
    };

    outputs = { self, nixpkgs, flake-utils }: flake-utils.lib.eachDefaultSystem (system:
        let
            pkgs = import nixpkgs { inherit system; };

            hesimp = pkgs.haskellPackages.callCabal2nix "hesimp" self { };
        in
        {
            packages.default = hesimp;

            devShells.default = pkgs.mkShell {
                name = "hesimp-dev-shell";
                packages = with pkgs; [
                    ghc
                    cabal-install
                    haskell-language-server
                    SDL2
                    pkg-config
                    glew
                    freetype
                ];
                PKG_CONFIG_PATH = pkgs.lib.makeSearchPath "lib/pkgconfig" [
                  pkgs.freetype
                ];
                shellHook = ''
                    export PROJECT_ROOT=$(pwd)
                '';
            };

            apps.default = {
                type = "app";
                program = "${hesimp}/bin/hesimp-gui";
            };
        }
    );

}