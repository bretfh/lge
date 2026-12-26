(asdf:defsystem #:orrery
  :entry-point "orrery:start"
  :description "Everything the engine has, in one picture"
  :author "Bret Horne"
  :depends-on (#:orrery/application #:lisp-graphics/browser)
  :components ((:file "browser")))

(asdf:defsystem #:orrery/application
  :description "Portable Orrery application"
  :depends-on (#:lisp-graphics/render #:lisp-graphics/game #:lisp-graphics/bindings #:lisp-graphics/ui-render #:lisp-graphics/ecs #:lisp-graphics/audio)
  :serial t
  :components ((:file "simulation") (:file "game")))
