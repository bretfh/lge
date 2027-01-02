(asdf:defsystem #:courtyard
  :entry-point "courtyard:start"
  :description "Courtyard scene and gate controls"
  :depends-on (#:lisp-graphics/scene)
  :components ((:file "application")))

(asdf:defsystem #:courtyard/application
  :depends-on (#:courtyard))

(asdf:defsystem #:courtyard/studio
  :description "Optional gate timing tools for Studio"
  :depends-on (#:lisp-graphics/project)
  :components ((:file "studio")))
