(asdf:defsystem #:flock
  :description "Boids: the engine's benchmark, and still no client code"
  :author "Bret Horne"
  :depends-on (#:lge2)
  :serial t
  :components ((:file "boids") (:file "simulation") (:file "game")))
