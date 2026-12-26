(asdf:defsystem "egg"
  :depends-on ("lisp-graphics/ui" "lisp-graphics/canvas")
  :entry-point "egg:start"
  :components ((:file "egg")))
