(defpackage #:lisp-graphics/ui/atlas
  (:use #:cl)
  (:import-from #:lisp-graphics/gl/font #:font #:measure #:wrap #:line-height))
(in-package #:lisp-graphics/ui/atlas)
(defmethod lisp-graphics/ui/metrics:measure ((font font) text &key size)
  (measure font text :size size))
(defmethod lisp-graphics/ui/metrics:wrap ((font font) text width &key size)
  (wrap font text width :size size))
(defmethod lisp-graphics/ui/metrics:line-height ((font font)) (line-height font))
