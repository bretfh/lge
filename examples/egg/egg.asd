(asdf:defsystem "egg"
  :depends-on ("lisp-graphics/ui" "lisp-graphics/canvas" "lisp-graphics/app")
  :entry-point "egg:start"
  :serial t
  :components ((:file "package") (:file "timer") (:file "main") (:file "egg"))
  :in-order-to ((asdf:test-op (asdf:test-op "egg/test"))))

(asdf:defsystem "egg/test"
  :depends-on ("egg")
  :components ((:file "test"))
  :perform (asdf:test-op (o c) (uiop:symbol-call :egg/test :run)))
