# Common Lisp / SDL3. The application path builds no custom host.
.PHONY: studio-lisp studio-lisp-check application application-mcp application-window-check application-wayland-check application-x11-check
studio-lisp:
	sh native/lisp --script tools/studio-lisp.lisp

application:
	sh native/lisp --non-interactive --eval '(asdf:load-system :lisp-graphics/demo)' \
	  --eval '(lisp-graphics/window/host:run (lisp-graphics/demo:fixture))'

application-mcp:
	@SDL_VIDEO_DRIVER=offscreen sh native/lisp --script tools/studio-app.lisp

application-window-check: application-wayland-check

application-wayland-check:
	@mkdir -p output/lisp-native
	python3 native/test-run guix shell --no-grafts sway wtype wlrctl python -- python3 test/native-wayland.py

application-x11-check:
	python3 native/test-run sh test/native-window

studio-lisp-check:
	@mkdir -p output/lisp-native
	python3 native/test-run sh test/native-suite

.PHONY: studio-source-check
studio-source-check:
	python3 native/test-run sh test/native-source

.PHONY: app-parity
app-parity:
	SDL_VIDEO_DRIVER=offscreen SDL_AUDIO_DRIVER=dummy guix shell --no-grafts -m manifest.scm -m native/manifest.scm -- \
	  sh -ec 'export LD_LIBRARY_PATH="$$GUIX_ENVIRONMENT/lib" CL_SOURCE_REGISTRY="$$PWD//:$$GUIX_ENVIRONMENT/share/common-lisp//" ASDF_OUTPUT_TRANSLATIONS="/:$$PWD/output/lisp-native/fasl/"; \
	    LGE_FIRST=sdl sbcl --no-userinit --no-sysinit --non-interactive --load test/app-load.lisp; \
	    LGE_FIRST=browser sbcl --no-userinit --no-sysinit --non-interactive --load test/app-load.lisp --load test/app-parity.lisp'
