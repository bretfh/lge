# Build, test and package LGE. Everything else is a command of ./lge.
.PHONY: build test release deps clean

SUITE ?=
VERSION ?= $(shell git describe --tags --always --dirty 2>/dev/null || echo unknown)

build: static/client.js
	./lge lisp --non-interactive --eval '(asdf:load-system :lisp-graphics/studio)'

static/client.js: $(wildcard src/client/*.lisp src/wire/*.lisp src/shared/*.lisp) src/build/client.lisp
	./lge lisp --non-interactive --eval '(asdf:load-system :lisp-graphics/browser)' --eval '(lisp-graphics/build/jscl:compile-client)'

test: static/client.js
	./lge lisp --non-interactive --load test/run.lisp --eval '(uiop:quit (if (apply (function lisp-graphics/test:run-tests) (uiop:split-string "$(strip $(SUITE))")) 1 0))'

release:
	sh native/release "$(VERSION)" "$(SIGNER)"

# Without guix: the pinned SBCL and the libraries in ocicl.csv.
deps:
	sh native/deps

clean:
	rm -rf output/fasl output/fasl-local static/client.js static/jscl.js
