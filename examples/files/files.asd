(asdf:defsystem "files"
  :description "A small file manager"
  :depends-on ("lisp-graphics/ui" "lisp-graphics/app" "sb-posix")
  :entry-point "files:start"
  :components ((:file "files")))
