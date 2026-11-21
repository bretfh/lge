.PHONY: check fixes math gl obj registry asset texture font keymap page client-live audio uniforms skin motion pose render widget widget-live lifecycle bang serve echo game showcase relay agrees live shots bench verify client example stage flock orrery arcade repl clean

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

obj:
	$(SBCL) --non-interactive --load test/obj.lisp

registry:
	$(SBCL) --non-interactive --load test/registry.lisp

texture:
	$(SBCL) --non-interactive --load test/texture.lisp

font:
	$(SBCL) --non-interactive --load test/font.lisp

keymap:
	$(SBCL) --non-interactive --load test/keymap.lisp

page:
	$(SBCL) --non-interactive --load test/page.lisp

audio:
	$(SBCL) --non-interactive --load test/audio.lisp

asset:
	$(SBCL) --non-interactive --load test/asset.lisp

uniforms:
	$(SBCL) --non-interactive --load test/uniforms.lisp

skin:
	$(SBCL) --non-interactive --load test/skin.lisp

motion:
	$(SBCL) --non-interactive --load test/motion.lisp

pose:
	$(SBCL) --non-interactive --load test/pose.lisp

render:
	$(SBCL) --non-interactive --load test/render.lisp

widget:
	$(SBCL) --non-interactive --load test/widget.lisp

widget-live: static/client.js
	$(SBCL) --non-interactive --load test/widget-live.lisp

lifecycle:
	$(SBCL) --non-interactive --load test/lifecycle.lisp

bang:
	$(SBCL) --non-interactive --load test/repl.lisp

serve:
	$(SBCL) --non-interactive --load test/serve.lisp

echo:
	$(SBCL) --non-interactive --load test/echo.lisp

game:
	$(SBCL) --non-interactive --load test/example.lisp

showcase:
	$(SBCL) --non-interactive --load test/orrery.lisp

relay:
	$(SBCL) --non-interactive --load test/relay.lisp

live:
	$(SBCL) --non-interactive --load test/live.lisp

client-live: static/client.js
	$(SBCL) --non-interactive --load test/client-live.lisp

agrees:
	$(SBCL) --non-interactive --load test/agrees.lisp

shots: static/client.js
	$(SBCL) --non-interactive --load test/shots.lisp $(URL) $(OUT)

bench: static/client.js
	$(SBCL) --non-interactive --load test/bench.lisp

flock: static/client.js
	$(SBCL) --load examples/flock/run.lisp

orrery: static/client.js
	$(SBCL) --load examples/orrery/run.lisp

arcade: static/client.js
	$(SBCL) --load examples/arcade/run.lisp

# repl is not in verify: it reads printed forms back with JSCL's own reader,
# which is the right test and costs a cross-compiler bootstrap to set up. Run it
# with the client build, not with the suite.
verify: check fixes math gl obj registry asset texture font keymap audio uniforms skin motion pose render widget lifecycle serve echo game showcase relay agrees live widget-live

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
