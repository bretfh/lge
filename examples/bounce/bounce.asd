(asdf:defsystem #:bounce
  :entry-point "bounce:start"
  :description "The engine's example: a game with no client code"
  :author "Bret Horne"
  :depends-on (#:bounce/application #:lisp-graphics/browser)
  :components ((:file "browser")))

(asdf:defsystem #:bounce/application
  :description "Portable Bounce application"
  :depends-on (#:lisp-graphics/render #:lisp-graphics/game)
  :serial t
  :components ((:file "simulation") (:file "game")))
