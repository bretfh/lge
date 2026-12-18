;; Miser sees #j inside suppressed JSCL branches. Restrict the dispatch
;; extension to these loads so it never changes the developer's readtable.
(let ((*readtable* (copy-readtable)))
  (load "native/reader.lisp")
  (load "src/shared/scalar.lisp")
  (load "src/shared/rnd.lisp")
  #-lge-offline-graph (load "src/client/sprite.lisp"))
