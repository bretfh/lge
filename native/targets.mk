RUN_TEST := CL_SOURCE_REGISTRY="$(CURDIR)/" sbcl --no-sysinit --no-userinit --script native/test-run.lisp
# The runtime is independent of the SDL application and its ASDF system.
GAME ?= $(if $(PROJECT),scene,bounce)
export LGE_DIST ?= output/miser/dist
export LGE_MISER_BUILD ?= $(CURDIR)/output/miser-cl
CANVAS_KIT := output/lisp-distribution/kit

.PHONY: native-play miser miser-play miser-repl miser-package runtimes miser-check miser-offline-check miser-examples-check
native-play miser-play miser-repl miser-package miser-offline-check: export GAME := $(GAME)
miser miser-play miser-repl miser-package miser-check miser-offline-check: export LGE_LISP := miser
native-play miser-play:
	sh native/lisp --script native/launch.lisp
miser:
	sh native/lisp -e '(asdf:load-system :lisp-graphics/app-sdl)'
miser-repl:
	LGE_ACTION=load sh native/lisp -l native/launch.lisp -i
runtimes:
	guix shell --no-grafts -m native/manifest.scm patchelf -- sh -ec 'sh native/miser/bootstrap; sh native/miser/runtimes'
miser-package: runtimes
	sh native/package
miser-check:
	sh native/lisp --script test/implementation.lisp
	SDL_VIDEO_DRIVER=offscreen SDL_AUDIO_DRIVER=dummy sh native/lisp --script test/app-examples.lisp
	SDL_VIDEO_DRIVER=offscreen SDL_AUDIO_DRIVER=dummy sh native/lisp --script test/app-sdl.lisp
miser-offline-check:
	$(RUN_TEST) sh -ec '$(MAKE) check-export GAME="$$GAME" LGE_DIST="$$LGE_TEST_DIR"'
.PHONY: check-export
check-export: miser-package
	guix shell --no-grafts -CF --no-cwd --expose="$(abspath $(LGE_DIST))/$(GAME)-linux-x86_64=/opt/game" -e '(list (@ (gnu packages gcc) gcc) "lib")' sdl3 libffi mesa bash-minimal coreutils -- sh -ec 'env -i HOME=/tmp LD_LIBRARY_PATH="$$GUIX_ENVIRONMENT/lib" SDL_AUDIO_DRIVER=dummy SDL_VIDEO_DRIVER=offscreen /opt/game --self-test'
	cd / && env -i HOME="$$HOME" SDL_VIDEO_DRIVER=offscreen SDL_AUDIO_DRIVER=dummy "$(abspath $(LGE_DIST))/$(GAME)-guix" --self-test
miser-examples-check:
	$(RUN_TEST) sh -ec '$(MAKE) check-exports LGE_DIST="$$LGE_TEST_DIR"'
.PHONY: check-exports
check-exports:
	@set -e; for game in bounce flock stage orrery arcade courtyard; do \
	  $(MAKE) check-export GAME=$$game; done
	$(MAKE) check-export GAME=studio-mesh PROJECT=native/test/studio-mesh/project.json

.PHONY: miser-rig-check miser-jester-project miser-jester miser-jester-check
miser-rig-check miser-jester-project miser-jester miser-jester-check studio-native-jester: export LGE_RIG := $(if $(LGE_RIG),$(LGE_RIG),../farreach/assets/jester-rig.glb)
miser-rig-check:
	@mkdir -p output/miser/test
	sh native/lisp --script native/test/rig-project.lisp
	$(MAKE) miser-offline-check GAME=rehearsal PROJECT=output/miser/test/rig-project.json
miser-jester-project:
	@mkdir -p output/miser/test
	sh native/lisp --script native/test/jester-project.lisp
miser-jester: miser-jester-project
	$(MAKE) miser-package GAME=jester PROJECT=output/miser/test/jester-project.json
miser-jester-check: miser-jester-project
	$(MAKE) miser-offline-check GAME=jester PROJECT=output/miser/test/jester-project.json
	native/sbcl --non-interactive --load native/test/jester-inspector.lisp

include native/studio/targets.mk

.PHONY: network-client
network-client:
	sh native/lisp --network --non-interactive --eval '(asdf:load-system :lisp-graphics/network)'
