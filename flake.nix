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
                ghc
                cabal-install
            ];

            mkApp = pkgs.stdenv.mkDerivation {
              pname = "hesimp";
              version = "0.0.1";
              src = self;

              nativeBuildInputs = with pkgs; [ cmake ];
              buildInputs = allPackages;

              buildPhase = ''

              '';

              installPhase = ''

              '';

              dontFixup = true;
            }
        in
        {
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