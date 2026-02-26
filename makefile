.PHONY: env

USER_SHELL := $(shell echo $$SHELL)
	
env:
	@echo "Entering Nix dev environment (using $(USER_SHELL))"
	nix develop --command $(USER_SHELL)

run: 
	@echo "Running package via `cabal run`"
	cabal run

bundle:
	@echo "Bundling executable for distribution"
	nix shell nixpkgs#macdylibbundler -c dylibbundler -x bundle/hesimp -d bundle/libs -b