(asdf:load-system :lisp-graphics/studio)
(in-package #:lisp-graphics/studio/native)
(load "native/studio/kit.lisp")
(apply #'bake-canvas (uiop:command-line-arguments))
