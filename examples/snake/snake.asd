(asdf:defsystem "snake"
  :depends-on ("lisp-graphics/ui" "lisp-graphics/canvas")
  :entry-point "snake:start"
  :components ((:file "snake")))
