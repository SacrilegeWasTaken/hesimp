.PHONY: env run-cli run-gui build bundle

USER_SHELL := $(shell echo $$SHELL)

env:
	nix develop --command $(USER_SHELL)

cli:
	cabal run hesimp

run:
	cabal run hesimp-gui

build:
	cabal build

bundle:
	nix shell nixpkgs#macdylibbundler -c dylibbundler -x bundle/hesimp -d bundle/libs -b