(defpackage #:lge2/ui/metrics
  (:use #:cl)
  (:export #:measure #:wrap #:line-height))
(in-package #:lge2/ui/metrics)
(defgeneric measure (font text &key size))
(defgeneric wrap (font text width &key size))
(defgeneric line-height (font))
