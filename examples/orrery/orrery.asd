(asdf:defsystem #:orrery
  :description "Everything the engine has, in one picture"
  :author "Bret Horne"
  :depends-on (#:lge2)
  :serial t
  :components ((:file "simulation") (:file "game")))
