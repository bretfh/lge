(asdf:defsystem #:stage
  :description "Three cubes through an offscreen target, and still no client code"
  :author "Bret Horne"
  :depends-on (#:lge2)
  :serial t
  :components ((:file "camera") (:file "game")))
