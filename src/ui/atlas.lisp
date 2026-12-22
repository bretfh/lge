(defpackage #:lge2/ui/atlas
  (:use #:cl)
  (:import-from #:lge2/gl/font #:font #:measure #:wrap #:line-height))
(in-package #:lge2/ui/atlas)
(defmethod lge2/ui/metrics:measure ((font font) text &key size)
  (measure font text :size size))
(defmethod lge2/ui/metrics:wrap ((font font) text width &key size)
  (wrap font text width :size size))
(defmethod lge2/ui/metrics:line-height ((font font)) (line-height font))
