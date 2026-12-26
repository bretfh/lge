# All Studio entry points use the same Common Lisp application.
.PHONY: studio-native studio-gpu studio-native-check studio-gpu-check studio-native-jester studio-gpu-walk
studio-native studio-gpu:
	sh native/lisp --script native/studio/start.lisp
studio-native-jester: miser-jester-project
	LGE_PROJECT=output/miser/test/jester-project.json sh native/lisp --script native/studio/start.lisp
studio-native-check: studio-lisp-check studio-ui-check studio-gpu-walk
	sh native/lisp --script native/studio/take-check.lisp
studio-gpu-check: studio-native-check studio-canvas-check
studio-gpu-walk:
	@mkdir -p output/lisp-native
	$(RUN_TEST) sh native/gpu/test-walk
.PHONY: studio-canvas-check studio-ui-check
studio-canvas-check:
	@mkdir -p output/lisp-native
	$(RUN_TEST) sh -ec 'exec native/studio/session "$$LGE_TEST_DIR/project.json" Sample' <native/studio/canvas-check.lisp
studio-ui-check:
	$(RUN_TEST) sh native/lisp --script test/studio-layout.lisp
	$(RUN_TEST) sh native/lisp --script examples/studio-concept/run.lisp --check
	$(RUN_TEST) sh native/lisp --script native/studio/safety-check.lisp
	$(RUN_TEST) sh native/lisp --script test/studio-style.lisp
	$(RUN_TEST) sh native/lisp --script test/studio-panels.lisp
	$(RUN_TEST) sh native/studio/ui-check
	$(RUN_TEST) sh -ec 'exec native/studio/session "$$LGE_TEST_DIR/project.json" Sample' <native/studio/workshop-check.lisp

$(CANVAS_KIT)/ready: runtimes $(wildcard native/canvas/*.lisp native/studio/canvas*.lisp native/application/*.lisp src/ui/*.lisp src/ui/*/*.lisp src/paint.lisp) native/studio/audio.lisp src/ui.lisp src/canvas.lisp src/resource.lisp lisp-graphics.asd
	LGE_LISP=miser sh native/lisp --script native/canvas/bootstrap.lisp
	touch $@

SDL_SRC := output/lisp-distribution/sdl-source-tree/CMakeLists.txt
GPU_SDL := output/lisp-distribution/sdl-gpu-build/libSDL3.a
$(SDL_SRC):
	sh native/studio/sdl source
$(GPU_SDL): $(SDL_SRC) native/studio/sdl
	guix shell alsa-lib pulseaudio vulkan-loader gcc-toolchain pkg-config cmake make wayland wayland-protocols libxkbcommon libx11 libxext libxrandr libxcursor libxi libxfixes mesa -- sh native/studio/sdl build

STUDIO_DIST := output/lisp-distribution
$(STUDIO_DIST)/libSDL3.so.0: $(GPU_SDL)
	mkdir -p $(STUDIO_DIST)
	guix shell --no-grafts gcc-toolchain patchelf -- sh -ec 'gcc -shared -Wl,-z,defs,-soname,libSDL3.so.0 -Wl,--whole-archive $< -Wl,--no-whole-archive -lm -ldl -pthread -o $@; patchelf --remove-rpath $@'

.PHONY: studio-native-package studio-native-package-check studio-linux-package studio-linux-package-check studio-gpu-package
studio-native-package: $(CANVAS_KIT)/ready
	sh native/lisp --script native/studio/start.lisp --package
STUDIO_TEST_ENV = env -i HOME="$$PWD" SDL_VIDEO_DRIVER=offscreen SDL_AUDIO_DRIVER=dummy LP_NUM_THREADS=3 MESA_SHADER_CACHE_DISABLE=true
studio-native-package-check: studio-native-package
	mkdir -p $(STUDIO_DIST)/empty
	cd $(STUDIO_DIST)/empty && $(STUDIO_TEST_ENV) ../lge-studio-guix --self-test
studio-linux-package: $(CANVAS_KIT)/ready $(STUDIO_DIST)/libSDL3.so.0
	sh native/studio/portable
studio-gpu-package: studio-linux-package
studio-linux-package-check: studio-linux-package
	guix shell -CF --no-grafts --no-cwd --expose="$$PWD/output/lisp-distribution/lge-studio-linux-x86_64=/opt/studio" mesa libffi sdl3 -e '(list (@ (gnu packages gcc) gcc) "lib")' zstd:lib pango cairo font-dejavu vulkan-loader bash-minimal coreutils -- sh -ec 'env -i HOME=/tmp XDG_DATA_DIRS="$$GUIX_ENVIRONMENT/share" LD_LIBRARY_PATH="$$GUIX_ENVIRONMENT/lib" SDL_AUDIO_DRIVER=dummy SDL_VIDEO_DRIVER=offscreen LP_NUM_THREADS=3 MESA_SHADER_CACHE_DISABLE=true /opt/studio --self-test'
.PHONY: studio-release studio-release-check
studio-release-check: studio-linux-package
	guix shell -CF --no-grafts --no-cwd --expose="$$PWD/output/lisp-distribution/lge-studio-linux-x86_64=/opt/studio" --expose="$$PWD/native/studio/release-check.lisp=/opt/check.lisp" mesa libffi sdl3 -e '(list (@ (gnu packages gcc) gcc) "lib")' zstd:lib pango cairo font-dejavu vulkan-loader bash-minimal coreutils tar gzip -- sh -ec 'env -i PATH="$$PATH" HOME=/tmp/person LGE_STUDIO_PLUGIN=/opt/check.lisp XDG_DATA_DIRS="$$GUIX_ENVIRONMENT/share" LD_LIBRARY_PATH="$$GUIX_ENVIRONMENT/lib" SDL_AUDIO_DRIVER=dummy SDL_VIDEO_DRIVER=offscreen LP_NUM_THREADS=3 MESA_SHADER_CACHE_DISABLE=true /opt/studio --self-test'
.PHONY: manual
manual:
	sh native/lisp --script tools/manual.lisp
studio-release: studio-release-check
	sh native/lisp --script tools/studio-release.lisp "$(VERSION)" "$(SIGNER)"

.PHONY: studio-collider studio-collider-package studio-collider-package-check studio-collider-live-check studio-collider-linux-package studio-collider-release-check
studio-collider-package: $(CANVAS_KIT)/ready
	sh native/lisp --collider --script native/studio/start.lisp --package-collider
studio-collider-package-check: studio-collider-package
	mkdir -p $(STUDIO_DIST)/empty
	cd $(STUDIO_DIST)/empty && $(STUDIO_TEST_ENV) ../lge-studio-collider-guix --self-test
	cd $(STUDIO_DIST)/empty && $(STUDIO_TEST_ENV) LGE_STUDIO_PLUGIN="$(CURDIR)/native/studio/collider/check.lisp" ../lge-studio-collider-guix
studio-collider: studio-collider-package
	$(STUDIO_DIST)/lge-studio-collider-guix
studio-collider-linux-package: $(CANVAS_KIT)/ready $(STUDIO_DIST)/libSDL3.so.0
	sh native/studio/portable collider
studio-collider-release-check: studio-collider-package-check studio-collider-linux-package
	$(RUN_TEST) sh native/studio/collider/release-check

# For this workstation only. Run pw-jack inside the shell so its library wins.
studio-collider-live-check:
	guix shell -L guix -m manifest.scm -m native/studio/collider/manifest.scm -- sh -ec '\
	  export CL_SOURCE_REGISTRY="$$GUIX_ENVIRONMENT/share/common-lisp//" ASDF_OUTPUT_TRANSLATIONS="/:$$PWD/output/miser/fasl/"; \
	  export JACK_NO_START_SERVER=1 SC_JACK_DEFAULT_INPUTS= SC_JACK_DEFAULT_OUTPUTS=; \
	  exec pw-jack sbcl --noinform --no-userinit --no-sysinit --eval "(require :asdf)" --script native/studio/collider/live.lisp'

.PHONY: studio-metal-shaders studio-metal-package
studio-metal-shaders:
	sh native/lisp --script native/studio/start.lisp --metal-check
studio-metal-package:
	sh native/gpu/macos
.PHONY: studio-metal-release
studio-metal-release: studio-metal-package
	mkdir -p $(STUDIO_DIST)/release
	ditto -c -k --keepParent "$(STUDIO_DIST)/LGE Studio.app" "$(STUDIO_DIST)/release/lge-studio-$(VERSION)-darwin-$(ARCH).zip"

.PHONY: studio-gpu-compare
studio-gpu-compare: studio-native-package
	$(RUN_TEST) sh native/gpu/compare.sh
