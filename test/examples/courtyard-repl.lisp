(require :asdf)
(asdf:load-system "lisp-graphics/world")

(defpackage #:courtyard-demo
  (:use #:cl)
  (:local-nicknames (#:world #:lisp-graphics/world)))
(in-package #:courtyard-demo)

(let* ((project (world:load-project "examples/courtyard/project.json"))
       (level (world:make-world project))
       (gate (world:find-actor level "west")))
  (world:interact level :target gate)
  (world:advance level :seconds 1.0)
  (world:state-value gate "amount"))
