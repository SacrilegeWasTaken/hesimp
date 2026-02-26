{
    description = "Haskell Simple Chess Engine";

    inputs = {
        nixpkgs.url = "github:NixOS/nixpkgs/nixpkgs-unstable";
        flake-utils.url = "github:numtide/flake-utils";
    };

    outputs = { self, nixpkgs, flake-utils }: flake-utils.lib.eachDefaultSystem (system:
        let
            pkgs = import nixpkgs { inherit system; config.allowUnfree = true; };

            packages = with pkgs; [
                haskell.compiler.ghc98
                cabal-install
            ];
        in
        {
            devShells.default = pkgs.makeShell {
                name = "Dev shell";
                packages = packages;
                shellHook = ''
                    export PROJECT_ROOT = $(pwd)
                '';
            }
        }
    );

}