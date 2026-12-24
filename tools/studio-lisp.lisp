(require :asdf)
(asdf:load-system :lisp-graphics/studio)
(let ((lisp-graphics/studio/native::*studio-dir* (merge-pathnames "output/studio-lisp/")))
  (lisp-graphics/studio/native::run-studio (uiop:command-line-arguments)))
