(asdf:load-system :lge2/studio-lisp)
(in-package #:lge2/studio/native)
(load "native/studio/kit.lisp")
(apply #'bake-canvas (uiop:command-line-arguments))
