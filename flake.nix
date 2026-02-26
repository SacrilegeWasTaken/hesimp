{
    description = "Haskell Simple Chess Engine";

    inputs = {
        nixpkgs.url = "github:NixOS/nixpkgs/nixpkgs-unstable";
        flake-utils.url = "github:numtide/flake-utils";
    };

    outputs = { self, nixpkgs, flake-utils }: flake-utils.lib.eachDefaultSystem (system:
        let
            pkgs = import nixpkgs { inherit system; };
            
            packages = with pkgs; [
                ghc
                cabal-install
            ];

            hesimp = pkgs.haskellPackages.callCabal2nix "hesimp" self { };
        in
        {
            packages.default = hesimp;

            devShells.default = pkgs.mkShell {
                name = "Dev shell";
                packages = packages;
                shellHook = ''
                    export PROJECT_ROOT = $(pwd)
                '';
            };
        }
    );

}