;;; Load the engine that a program is built from. The program's own system comes after.
(require :asdf)
(asdf:load-system :lisp-graphics/app-sdl)
(asdf:load-system :lisp-graphics/canvas)
(lisp-graphics/gpu:cache-overlay-shaders :metal (uiop:os-macosx-p))
#+sbcl (lisp-graphics/window:prepare-image)
(dolist (name (asdf:already-loaded-systems))
  (asdf:clear-system name)
  (asdf:register-immutable-system name))
