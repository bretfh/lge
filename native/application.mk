# Common Lisp / SDL3. The application path builds no custom host.
.PHONY: studio-lisp studio-lisp-check application application-mcp application-window-check application-wayland-check application-x11-check
studio-lisp:
	sh native/lisp --script tools/studio-lisp.lisp

application:
	sh native/lisp --non-interactive --eval '(asdf:load-system :lge2/application)' \
	  --eval '(lge2/app:run (lge2/app:fixture))'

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
