.PHONY: env cli run build bundle

USER_SHELL := $(shell echo $$SHELL)

env:
	nix develop --command $(USER_SHELL)

cli:
	nix develop --command cabal run hesimp

run:
	nix develop --command cabal run hesimp-gui

build:
	nix develop --command cabal build

bundle:
	nix shell nixpkgs#macdylibbundler -c dylibbundler -x bundle/hesimp -d bundle/libs -b