(asdf:defsystem "files"
  :description "A small file manager"
  :depends-on ("lisp-graphics/ui" "lisp-graphics/app" "lisp-graphics/files")
  :entry-point "files:start"
  :components ((:file "files")))
