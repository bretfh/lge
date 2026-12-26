(asdf:defsystem #:arcade
  :entry-point "arcade:start"
  :description "Three cabinets in a dark room, and one light over the middle"
  :author "Bret Horne"
  :depends-on (#:arcade/application #:lisp-graphics/browser)
  :components ((:file "browser")))

(asdf:defsystem #:arcade/application
  :description "Portable Arcade application"
  :depends-on (#:lisp-graphics/render #:lisp-graphics/game #:lisp-graphics/bindings #:lisp-graphics/ui-render)
  :serial t
  :components ((:file "game")))
