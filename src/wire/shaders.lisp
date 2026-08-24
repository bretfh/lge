(defpackage #:lge2/wire/shaders
  (:use #:cl #:lge2/wire/frame)
  (:export #:shaders #:shaders-programs))
(in-package #:lge2/wire/shaders)

(defframe shaders ()
  (programs :raw))
