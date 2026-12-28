.PHONY: build serve clean

build:
	opam exec -- dune build src/main.bc.js --profile=release
	@mkdir -p dist
	cp -R web/* dist/
	install -m 644 _build/default/src/main.bc.js dist/spaceking.js

serve: build
	python3 -m http.server -d dist 8080

clean:
	rm -rf _build dist
