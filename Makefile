.PHONY: check fixes math gl texture skin render serve game relay agrees live shots bench verify client example stage flock repl clean

SBCL := ./lge2-sbcl --eval "(require :asdf)"

CLIENT_SRC := $(wildcard src/client/*.lisp src/wire/*.lisp src/shared/*.lisp)

check:
	$(SBCL) --non-interactive --load test/check.lisp

fixes:
	$(SBCL) --non-interactive --load test/fixes.lisp

math:
	$(SBCL) --non-interactive --load test/math.lisp

gl:
	$(SBCL) --non-interactive --load test/gl.lisp

texture:
	$(SBCL) --non-interactive --load test/texture.lisp

skin:
	$(SBCL) --non-interactive --load test/skin.lisp

render:
	$(SBCL) --non-interactive --load test/render.lisp

serve:
	$(SBCL) --non-interactive --load test/serve.lisp

game:
	$(SBCL) --non-interactive --load test/example.lisp

relay:
	$(SBCL) --non-interactive --load test/relay.lisp

live:
	$(SBCL) --non-interactive --load test/live.lisp

agrees:
	$(SBCL) --non-interactive --load test/agrees.lisp

shots: static/client.js
	$(SBCL) --non-interactive --load test/shots.lisp $(URL) $(OUT)

bench:
	$(SBCL) --non-interactive --load test/bench.lisp

flock: static/client.js
	$(SBCL) --load examples/flock/run.lisp

verify: check fixes math gl texture skin render serve game relay agrees live

client: static/client.js

static/client.js: $(CLIENT_SRC) src/build/client.lisp
	$(SBCL) --non-interactive \
	  --eval "(asdf:load-system :lge2)" \
	  --eval "(lge2/build/jscl:compile-client)"

example: static/client.js
	$(SBCL) --load examples/bounce/run.lisp

repl:
	$(SBCL) --eval "(asdf:load-system :lge2)"

clean:
	rm -f static/client.js static/jscl.js
	rm -rf $(HOME)/.cache/common-lisp/lge2

stage: static/client.js
	$(SBCL) --load examples/stage/run.lisp
