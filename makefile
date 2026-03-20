.PHONY: env cli run build bundle ffi-test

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

ffi-test:
	nix develop --command cabal exec -- ghc -no-hs-main ffi/ffi_test.c lib/Hesimp/FFI.hs -ilib -iffi -o ffi/ffi_test
	nix develop --command ./ffi/ffi_test