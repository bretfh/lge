(asdf:defsystem #:bounce
  :description "The engine's example: a game with no client code"
  :author "Bret Horne"
  :depends-on (#:lge2)
  :serial t
  :components ((:file "simulation") (:file "game")))
