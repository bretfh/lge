(asdf:defsystem #:flock
  :entry-point "flock:start"
  :description "Boids: the engine's benchmark, and still no client code"
  :author "Bret Horne"
  :depends-on (#:flock/application #:lisp-graphics/browser)
  :components ((:file "browser")))

(asdf:defsystem #:flock/application
  :description "Portable Flock application"
  :depends-on (#:lisp-graphics/render #:lisp-graphics/game #:lisp-graphics/bindings #:lisp-graphics/ecs)
  :serial t
  :components ((:file "boids") (:file "simulation") (:file "game")))
