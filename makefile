.PHONY: env run-cli run-gui build bundle

USER_SHELL := $(shell echo $$SHELL)

env:
	@echo "Entering Nix dev environment (using $(USER_SHELL))"
	nix develop --command $(USER_SHELL)

run-cli:
	@echo "Running CLI via Nix dev shell + cabal"
	nix develop --command cabal run hesimp

run-gui:
	@echo "Running GUI via nix run (flake default app)"
	nix run

build:
	@echo "Building package via nix build"
	nix build

bundle:
	@echo "Bundling executable for distribution using macdylibbundler from Nix"
	nix shell nixpkgs#macdylibbundler -c dylibbundler -x bundle/hesimp -d bundle/libs -b