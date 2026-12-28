;;; Compile the libraries LGE is built on, without LGE.
(require :asdf)
(asdf:load-asd (asdf:system-relative-pathname :lisp-graphics "lisp-graphics.asd"))
(let ((names (loop for system in (asdf:registered-systems)
                   when (and (uiop:string-prefix-p "lisp-graphics" system) (not (equal system "lisp-graphics/collider")))
                     append (asdf:system-depends-on (asdf:find-system system)))))
  (handler-bind ((warning #'muffle-warning))
    (dolist (name (remove-duplicates (mapcar #'asdf:coerce-name names) :test #'equal))
      (unless (uiop:string-prefix-p "lisp-graphics" name) (asdf:load-system name)))))
