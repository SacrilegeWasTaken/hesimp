.PHONY: env

USER_SHELL := $(shell echo $$SHELL)
	
env:
	@echo "Entering Nix dev environment (using $(USER_SHELL))"
	nix develop --command $(USER_SHELL)

run: 
	@echo "Running package via `cabal run`"
	cabal run