# Optional Linux player. Normal SBCL and browser builds need no Miser checkout.
GAME ?= $(if $(PROJECT),scene,bounce)
miser-play miser-prepare miser-package miser-repl miser-offline-check: export GAME := $(GAME)
miser-package miser-offline-check: export LGE_DIST := output/miser/dist
.NOTPARALLEL: miser-check
MISER_OUT := output/miser
MISER_WORLD := $(MISER_OUT)/toolchain/build/subsets/lge.mir
MISER_LISP := native/load.lisp native/save.lisp native/reader.lisp \
              src/shared/scalar.lisp src/shared/rnd.lisp src/client/sprite.lisp
MISER_SDL_SRC := $(MISER_OUT)/offline/sdl-source-tree/CMakeLists.txt
MISER_SDL := $(MISER_OUT)/offline/sdl-build/libSDL3.a
MISER_SDL_AUDIO := $(MISER_OUT)/offline/sdl-audio-build/libSDL3.a

.PHONY: miser-prepare miser miser-play miser-repl miser-package miser-check miser-live-check miser-browser-check miser-offline-check

$(MISER_WORLD): native/lge.sexp native/bootstrap
	native/bootstrap

$(MISER_OUT)/client.mir: $(MISER_WORLD) $(MISER_LISP) native/graph.lisp native/client.lisp native/vm
	native/vm native/client.lisp

$(MISER_OUT)/schema.h: native/schema.lisp native/sbcl $(wildcard src/wire/*.lisp) lge2.asd
	@mkdir -p $(MISER_OUT)
	native/sbcl --non-interactive --load native/schema.lisp

$(MISER_OUT)/client: $(MISER_OUT)/client.mir $(MISER_OUT)/schema.h native/link native/env $(wildcard native/host/*)
	native/env native/link

miser: $(MISER_OUT)/client

miser-play: miser
	native/sbcl --load native/play.lisp

miser-repl: miser-prepare $(MISER_WORLD)
	native/vm -l "output/miser/offline/$$GAME/game.lisp" -l "output/miser/offline/$$GAME/game-repl.lisp" -i

$(MISER_SDL_SRC):
	native/offline/sdl source

$(MISER_SDL): $(MISER_SDL_SRC) native/offline/sdl native/offline/toolchain
	native/offline/toolchain native/offline/sdl build

$(MISER_SDL_AUDIO): $(MISER_SDL_SRC) native/offline/sdl native/offline/toolchain
	LGE_AUDIO=yes native/offline/toolchain native/offline/sdl build

miser-prepare:
	native/offline/prepare

miser-package: miser-prepare $(MISER_WORLD)
	@if grep -qx yes "$(MISER_OUT)/offline/$$GAME/game.audio"; then \
	    $(MAKE) $(MISER_SDL_AUDIO); else $(MAKE) $(MISER_SDL); fi
	native/offline/package

miser-live-check: miser
	@set -e; for game in bounce orrery stage; do \
	    GAME=$$game native/sbcl --non-interactive --load native/test/live.lisp; \
	done

miser-browser-check:
	native/sbcl --non-interactive --load native/test/browser.lisp --load test/example.lisp

miser-offline-check: miser-package
	native/offline/check

.PHONY: miser-examples-check
miser-examples-check:
	$(MAKE) miser-offline-check GAME=bounce GAME_DIR=examples/bounce
	$(MAKE) miser-offline-check GAME=flock GAME_DIR=examples/flock
	$(MAKE) miser-offline-check GAME=stage GAME_DIR=examples/stage
	$(MAKE) miser-offline-check GAME=orrery GAME_DIR=examples/orrery
	$(MAKE) miser-offline-check GAME=courtyard GAME_DIR=examples/courtyard
	$(MAKE) miser-offline-check GAME=studio-mesh PROJECT=native/test/studio-mesh/project.json LGE_DIST=output/miser/test/dist
	$(MAKE) miser-offline-check GAME=asset-test GAME_DIR=native/test/bundle LGE_DIST=output/miser/test/dist

miser-check: miser-live-check miser-examples-check miser-browser-check

# Optional integration test with the local Farreach Jester, outside the
# default suite so an LGE checkout alone can still run miser-check.
.PHONY: miser-rig-check
miser-rig-check: export LGE_RIG := $(if $(LGE_RIG),$(LGE_RIG),../farreach/assets/jester-rig.glb)
miser-rig-check:
	@mkdir -p output/miser/test
	native/sbcl --non-interactive --load native/test/rig-project.lisp
	$(MAKE) miser-offline-check GAME=rehearsal PROJECT=output/miser/test/rig-project.json
	native/sbcl --non-interactive --load native/test/rig-reference.lisp
	native/vm -l output/miser/offline/rehearsal/game.lisp native/test/rig-miser.lisp

.PHONY: miser-jester-project miser-jester miser-jester-check
miser-jester-project miser-jester miser-jester-check studio-native-jester: export LGE_RIG := $(if $(LGE_RIG),$(LGE_RIG),../farreach/assets/jester-rig.glb)
miser-jester-project:
	@mkdir -p output/miser/test
	native/sbcl --non-interactive --load native/test/jester-project.lisp

miser-jester: miser-jester-project
	$(MAKE) miser-package GAME=jester PROJECT=output/miser/test/jester-project.json

miser-jester-check: miser-jester-project
	$(MAKE) miser-offline-check GAME=jester PROJECT=output/miser/test/jester-project.json
	native/sbcl --non-interactive --load native/test/jester-reference.lisp
	native/vm -l output/miser/offline/jester/game.lisp native/test/jester-miser.lisp
	native/sbcl --non-interactive --load native/test/jester-inspector.lisp

# Native Studio uses SBCL directly. It shares the GLES renderer with Miser.
.PHONY: studio-native studio-native-check studio-native-jester
output/studio-native/build/studio.so: $(wildcard native/studio/*.cpp native/studio/*.h native/studio/*.inc native/canvas/*.h) native/studio/build native/host/graph.c native/host/graph.h native/host/texture.inc native/host/score.h native/offline/decode.h
	sh native/studio/build

studio-native: output/studio-native/build/studio.so
	native/sbcl --script native/studio/start.lisp

studio-native-jester: output/studio-native/build/studio.so
	native/sbcl --script native/studio/start.lisp --jester

studio-native-check: output/studio-native/build/studio.so
	native/sbcl --script native/studio/take-check.lisp
	SDL_AUDIO_DRIVER=dummy SDL_VIDEO_DRIVER=offscreen EGL_PLATFORM=surfaceless LP_NUM_THREADS=3 native/sbcl --script native/studio/start.lisp --check

CANVAS_KIT := output/studio-native/kit
$(CANVAS_KIT)/ready: $(MISER_WORLD) $(MISER_SDL_AUDIO) native/canvas/link native/host/spritevm.c native/host/score.h $(wildcard native/canvas/*.[ch])
	mkdir -p $(CANVAS_KIT)
	LGE_AUDIO=yes native/offline/toolchain native/canvas/link "$(CURDIR)" "$(CURDIR)/$(CANVAS_KIT)" "$(CURDIR)/$(CANVAS_KIT)" player template
	cp output/miser/toolchain/build/miser-vm $(CANVAS_KIT)/vm-linux
	guix shell patchelf -- patchelf --remove-rpath --set-interpreter /lib64/ld-linux-x86-64.so.2 $(CANVAS_KIT)/vm-linux
	touch $@

.PHONY: studio-native-package studio-native-package-check
studio-native-package: $(CANVAS_KIT)/ready output/studio-native/build/studio.so
	@mkdir -p output/studio-native/dist
	native/sbcl --script native/studio/start.lisp --package

studio-native-package-check: studio-native-package
	@mkdir -p output/studio-native/empty
	cd output/studio-native/empty && env -i HOME="$$PWD" SDL_VIDEO_DRIVER=offscreen EGL_PLATFORM=surfaceless LP_NUM_THREADS=3 MESA_SHADER_CACHE_DISABLE=true ../dist/lge-studio-guix --self-test

output/studio-native/sdl-build/libSDL3.a: $(MISER_SDL_SRC) native/offline/sdl native/offline/toolchain
	LGE_AUDIO=yes native/offline/toolchain native/offline/sdl studio

.PHONY: studio-linux-package studio-linux-package-check
studio-linux-package: $(CANVAS_KIT)/ready output/studio-native/build/studio.so output/studio-native/sdl-build/libSDL3.a
	sh native/studio/portable

studio-linux-package-check: studio-linux-package
	guix shell -CF --no-cwd --expose="$(CURDIR)/output/studio-native/dist/lge-studio-linux-x86_64=/opt/studio" mesa gcc-toolchain zstd:lib bash-minimal coreutils -- env -i HOME=/tmp SDL_VIDEO_DRIVER=offscreen EGL_PLATFORM=surfaceless LP_NUM_THREADS=3 MESA_SHADER_CACHE_DISABLE=true /opt/studio --self-test

.PHONY: studio-canvas-check
studio-canvas-check: output/studio-native/build/studio.so
	native/studio/session output/studio-native/canvas/check-$$(date +%s)/project.json Sample <native/studio/canvas-check.lisp

.PHONY: studio-ui-check
studio-ui-check: output/studio-native/build/studio.so
	native/sbcl --script native/studio/safety-check.lisp
	native/studio/ui-check

# Optional Studio builds with cl-collider. Only preview and freeze need scsynth.
.PHONY: studio-collider-package
studio-collider-package: $(CANVAS_KIT)/ready output/studio-native/build/studio.so
	@mkdir -p output/studio-native/dist
	native/sbcl --collider --script native/studio/start.lisp --package-collider

.PHONY: studio-collider-package-check studio-collider-live-check
studio-collider-package-check: studio-collider-package
	@mkdir -p output/studio-native/audio-check/empty
	cd output/studio-native/audio-check/empty && env -i HOME="$$PWD" SDL_VIDEO_DRIVER=offscreen EGL_PLATFORM=surfaceless LP_NUM_THREADS=3 MESA_SHADER_CACHE_DISABLE=true ../../dist/lge-studio-collider-guix --self-test
	cd output/studio-native/audio-check/empty && env -i HOME="$$PWD" SDL_VIDEO_DRIVER=offscreen SDL_AUDIO_DRIVER=dummy EGL_PLATFORM=surfaceless LP_NUM_THREADS=3 MESA_SHADER_CACHE_DISABLE=true LGE_STUDIO_PLUGIN="$(CURDIR)/native/studio/collider/check.lisp" ../../dist/lge-studio-collider-guix

# For this workstation only. Run pw-jack inside the shell so its library wins.
studio-collider-live-check:
	guix shell -L guix -m manifest.scm -m native/studio/collider/manifest.scm -- sh -ec '\
	  export CL_SOURCE_REGISTRY="$$GUIX_ENVIRONMENT/share/common-lisp//" ASDF_OUTPUT_TRANSLATIONS="/:$$PWD/output/miser/fasl/"; \
	  export JACK_NO_START_SERVER=1 SC_JACK_DEFAULT_INPUTS= SC_JACK_DEFAULT_OUTPUTS=; \
	  exec pw-jack sbcl --noinform --no-userinit --no-sysinit --eval "(require :asdf)" --script native/studio/collider/live.lisp'

.PHONY: studio-collider
studio-collider: studio-collider-package
	output/studio-native/dist/lge-studio-collider-guix

.PHONY: studio-collider-linux-package
studio-collider-linux-package: $(CANVAS_KIT)/ready output/studio-native/build/studio.so output/studio-native/sdl-build/libSDL3.a
	sh native/studio/portable collider

.PHONY: studio-collider-release-check
studio-collider-release-check: studio-collider-package-check studio-collider-linux-package
	sh native/studio/collider/release-check
