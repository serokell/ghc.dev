.PHONY: clean build playground
build: playground
	cabal v2-run ghc-dev-webgen out
playground:
	cd playground/frontend && npm ci && npm run build -- --outDir ../../out/playground --emptyOutDir
clean:
	rm -r out
