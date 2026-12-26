(require :asdf)
(asdf:load-system :lisp-graphics/team)
(destructuring-bind (&optional (directory "./") (outcome "checks.json")) (uiop:command-line-arguments)
  (lisp-graphics/studio/check:main directory (merge-pathnames outcome (uiop:getcwd))))
