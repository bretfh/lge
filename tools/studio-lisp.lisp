(require :asdf)
(asdf:load-system :lge2/studio-lisp)
(let ((lge2/studio/native::*studio-dir* (merge-pathnames "output/studio-lisp/")))
  (lge2/studio/native::run-studio (uiop:command-line-arguments)))
