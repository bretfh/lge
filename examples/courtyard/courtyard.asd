(asdf:defsystem #:courtyard
  :entry-point "courtyard:start"
  :description "Courtyard scene and gate controls"
  :depends-on (#:lisp-graphics/scene)
  :components ((:file "application")))

(asdf:defsystem #:courtyard/application
  :depends-on (#:courtyard))
