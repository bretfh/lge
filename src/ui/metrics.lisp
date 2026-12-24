(defpackage #:lisp-graphics/ui/metrics
  (:use #:cl)
  (:export #:measure #:wrap #:line-height))
(in-package #:lisp-graphics/ui/metrics)
(defgeneric measure (font text &key size))
(defgeneric wrap (font text width &key size))
(defgeneric line-height (font))
