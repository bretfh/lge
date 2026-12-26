.PHONY: check fixes math gl obj registry asset texture font keymap page client-live audio uniforms skin motion pose render widget widget-live lifecycle bang serve echo game showcase relay agrees live shots bench verify client example stage flock orrery arcade repl clean

SBCL := ./lisp-graphics-sbcl --eval "(require :asdf)"

FOREIGN ?=
VERSION ?= $(shell git describe --tags --always --dirty 2>/dev/null || echo unknown)
OS := $(shell uname -s | tr A-Z a-z)
ARCH := $(shell uname -m)
SBCL_VERSION := 2.6.8
SBCL_PLATFORM := $(if $(filter arm64 aarch64,$(ARCH)),arm64,x86-64)-$(if $(filter darwin,$(OS)),darwin,linux-glibc2.19)
SBCL_ROOT := $(CURDIR)/sbcl/$(SBCL_VERSION)
PINNED_SBCL := $(SBCL_ROOT)/bin/sbcl
ifneq ($(FOREIGN),)
export LGE_LOCAL := 1
export PATH := $(SBCL_ROOT)/bin:$(PATH)
endif

.PHONY: deps sbcl sbcl-bin
deps:
ifeq ($(FOREIGN),)
	@echo "guix has them: manifest.scm"
else
	sbcl --no-userinit --non-interactive --load deps.lisp
endif
sbcl: $(PINNED_SBCL)
$(PINNED_SBCL):
	mkdir -p sbcl
	curl -fsSL https://github.com/roswell/sbcl_bin/releases/download/$(SBCL_VERSION)/sbcl-$(SBCL_VERSION)-$(SBCL_PLATFORM)-binary.tar.bz2 | tar xj -C sbcl
	cd sbcl/sbcl-$(SBCL_VERSION)-$(SBCL_PLATFORM) && INSTALL_ROOT="$(SBCL_ROOT)" sh install.sh >/dev/null
	rm -rf sbcl/sbcl-$(SBCL_VERSION)-$(SBCL_PLATFORM)
	$(PINNED_SBCL) --version
sbcl-bin:
	@echo "$(SBCL_ROOT)/bin"

CLIENT_SRC := $(wildcard src/client/*.lisp src/wire/*.lisp src/shared/*.lisp)

.PHONY: protocol-check
protocol-check:
	$(SBCL) --non-interactive --load test/protocol.lisp

check: protocol-check
	$(RUN_TEST) sh native/lisp --script test/api.lisp
	$(SBCL) --non-interactive --load test/app.lisp
	$(SBCL) --non-interactive --load test/check.lisp

.PHONY: studio scene-check play-project studio-check documentation-check studio-baseline
FARREACH ?= ../farreach
LGE_PIPELINE ?= ../3dpipeline
studio-baseline:
	@mkdir -p output/a01
	@set -e; run=$$(mktemp -d "$(CURDIR)/output/a01/run-XXXXXX"); \
	  echo "Studio evidence in $$run"; \
	  LGE2="$(CURDIR)" PIPELINE3D="$$run/3dpipeline" LGE_BASELINE="$$run" \
	  FARREACH="$(abspath $(FARREACH))" LGE_PIPELINE="$(abspath $(LGE_PIPELINE))" \
	  ./lisp-graphics-sbcl --script test/a01/run.lisp

studio:
	./lisp-graphics-sbcl --script tools/studio.lisp

.PHONY: studio-mcp studio-mcp-check studio-actions-check studio-live-check studio-agent-demo
studio-agent-demo:
	@mkdir -p output/a04
	@set -e; export LGE_STORE=$$(mktemp -d "$(CURDIR)/output/a04/demo-XXXXXX")/store; \
	  echo "Studio proposal example $$LGE_STORE"; \
	  LGE_MCP_TEST="$$LGE_STORE" $(SBCL) --non-interactive --eval '(push :studio-example *features*)' --load test/studio-mcp.lisp; \
	  ./lisp-graphics-sbcl --script tools/studio.lisp

.PHONY: studio-replay-check studio-motion-check
studio-replay-check:
	@if test -n "$$LGE_BASELINE"; then \
	  for model in jester-rig warrior-rig reordered; do \
	    LGE_PICK_FIXTURE=$$model $(SBCL) --non-interactive --load test/studio-replay.lisp || exit 1; \
	  done; \
	else $(SBCL) --non-interactive --load test/studio-replay.lisp; fi

studio-motion-check:
	LGE_RIG="$(or $(LGE_RIG),$(FARREACH)/assets/jester-rig.glb)" sh native/lisp --script test/studio-motion.lisp

studio-live-check:
	$(SBCL) --non-interactive --load test/studio-live.lisp

studio-actions-check: studio-drafts-check

studio-mcp:
	@./lisp-graphics-sbcl --script tools/studio-agent.lisp serve

studio-mcp-check:
	@mkdir -p output/a04
	@set -e; export LGE_MCP_TEST=$$(mktemp -d "$(CURDIR)/output/a04/mcp-XXXXXX"); \
	  echo "Studio MCP check $$LGE_MCP_TEST"; \
	  $(SBCL) --non-interactive --load test/studio-mcp.lisp

play-project:
	LGE_MODE=play ./lisp-graphics-sbcl --script tools/studio.lisp

documentation-check:
	$(SBCL) --non-interactive --load test/documentation.lisp

.PHONY: studio-operations-check
studio-operations-check:
	$(SBCL) --non-interactive --load test/operations.lisp

.PHONY: studio-revision-check
studio-revision-check:
	@mkdir -p output/a03
	@set -e; export LGE_REVISION_TEST=$$(mktemp -d "$(CURDIR)/output/a03/restart-XXXXXX"); \
	  echo "Studio revision test $$LGE_REVISION_TEST"; \
	  for mode in start before after restart; do \
	    rc=0; LGE_REVISION_MODE=$$mode $(SBCL) --non-interactive --load test/revisions.lisp || rc=$$?; \
	    case $$mode in before|after) test $$rc = 73 ;; *) test $$rc = 0 ;; esac; \
	  done

scene-check: documentation-check studio-operations-check
	$(SBCL) --non-interactive --load test/scene.lisp

studio-check: scene-check studio-drafts-check
	$(SBCL) --non-interactive --load test/studio-page.lisp

.PHONY: studio-drafts-check
studio-drafts-check:
	sh native/lisp --script test/drafts.lisp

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
	for test in resource shared-batch socket-pressure asset-retirement asset-delivered-retirement session-release; do \
	  $(SBCL) --non-interactive --load test/$$test.lisp || exit 1; done

bang:
	$(SBCL) --non-interactive --load test/repl.lisp

serve:
	$(SBCL) --non-interactive --load test/serve.lisp

echo:
	$(SBCL) --non-interactive --load test/echo.lisp

game: static/client.js
	$(SBCL) --non-interactive --load test/example.lisp

showcase: static/client.js
	$(SBCL) --non-interactive --load test/orrery.lisp

relay:
	$(SBCL) --non-interactive --load test/relay.lisp

live: static/client.js
	$(SBCL) --non-interactive --load test/live.lisp

client-live: static/client.js
	$(SBCL) --non-interactive --load test/client-live.lisp
	$(SBCL) --non-interactive --load test/app-browser.lisp
	$(SBCL) --non-interactive --load test/page-view.lisp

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

# Run "make bang" separately. It bootstraps the JSCL cross-compiler
# to read printed forms with the browser's own reader.
.PHONY: verify-engine
verify-engine: fixes math gl obj registry asset texture font keymap audio uniforms skin motion pose render widget lifecycle serve echo
verify: check verify-engine game showcase relay agrees live widget-live

client: static/client.js

static/client.js: $(CLIENT_SRC) src/build/client.lisp
	$(SBCL) --non-interactive \
	  --eval "(asdf:load-system :lisp-graphics/browser)" \
	  --eval "(lisp-graphics/build/jscl:compile-client)"

example: static/client.js
	$(SBCL) --load examples/bounce/run.lisp

repl:
	$(SBCL) --eval "(asdf:load-system :lisp-graphics/browser)"

clean:
	rm -f static/client.js static/jscl.js
	rm -rf $(HOME)/.cache/common-lisp/lisp-graphics

stage: static/client.js
	$(SBCL) --load examples/stage/run.lisp

include native/targets.mk
include native/application.mk
