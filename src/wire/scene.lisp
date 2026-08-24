(defpackage #:lge2/wire/scene
  (:use #:cl #:lge2/wire/frame)
  (:export #:config #:config-width #:config-height #:config-clear #:config-program #:config-shape
           #:scene #:scene-packed #:scene-tint #:scene-count #:scene-time
           #:quantise #:+angle-scale+
           #:act #:act-name #:act-down #:act-x #:act-y))
(in-package #:lge2/wire/scene)

(defparameter +angle-scale+ 10430.0
  "Radians to sixteen bits: 65536 / two pi, near enough. A tenth of a degree of
resolution, which is finer than a triangle seven pixels across can show.")

(defframe config ()
  (width :int)
  (height :int)
  (clear :vector)
  (program :string)
  (shape :string))

(defframe scene ()
  (packed :u16-blob)
  (tint :u32-blob)
  (count :int)
  (time :float))

(defframe act (:from :client)
  (name :string)
  (down :bool)
  (x :float)
  (y :float))
