(defpackage #:lisp-graphics/wire/mouse
  (:use #:cl #:lisp-graphics/wire/frame)
  (:export #:mouse #:mouse-free #:mouse-cursor #:mouse-loose #:+mouse-key+))
(in-package #:lisp-graphics/wire/mouse)

(defparameter +mouse-key+ "mouse")

(defframe mouse ()
  (free :bool)
  (cursor :string)
  (loose :bool))
