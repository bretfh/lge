(asdf:defsystem #:stage
  :entry-point "stage:start"
  :description "Three cubes through an offscreen target, and still no client code"
  :author "Bret Horne"
  :depends-on (#:stage/application #:lisp-graphics/browser)
  :components ((:file "browser")))

(asdf:defsystem #:stage/application
  :description "Portable Stage application"
  :depends-on (#:alexandria #:lisp-graphics/render #:lisp-graphics/game #:lisp-graphics/bindings #:lisp-graphics/ui-render)
  :serial t
  :components ((:file "camera") (:file "game")))
