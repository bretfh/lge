(defpackage #:lge2/wire/mouse
  (:use #:cl #:lge2/wire/frame)
  (:export #:mouse #:mouse-free #:mouse-cursor #:mouse-loose #:+mouse-key+))
(in-package #:lge2/wire/mouse)

(defparameter +mouse-key+ "mouse")

(defframe mouse ()
  (free :bool)
  (cursor :string)
  (loose :bool))
