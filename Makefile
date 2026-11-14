# Run inside `nix develop` (the default shell is the Miso GHC-JS toolchain).
JS_GHC := javascript-unknown-ghcjs-ghc
JS_PKG := javascript-unknown-ghcjs-ghc-pkg
JS_OPTIONS := --with-ghc=$(JS_GHC) --with-hc-pkg=$(JS_PKG)

.PHONY: init js serve clean

init:
	cabal update $(JS_OPTIONS)

js:
	cabal build $(JS_OPTIONS) exe:exercise-tracker
	@mkdir -p public
	@cp static/index.html public/index.html
	@set -eu; \
	  bundle=$$(find dist-newstyle/build -type f -path '*/exercise-tracker.jsexe/all.js' -print -quit); \
	  if [ -z "$$bundle" ]; then echo 'Could not find GHC-JS all.js output.' >&2; exit 1; fi; \
	  bunx --bun swc "$$bundle" -o public/index.js

serve:
	http-server public -a 127.0.0.1 -p 8080 -c-1

clean:
	rm -rf dist-newstyle public
