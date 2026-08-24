(defpackage #:lge2/wire/scene
  (:use #:cl #:lge2/wire/frame)
  (:export #:config #:config-width #:config-height #:config-clear #:config-program #:config-shape
           #:scene #:scene-quads #:scene-count #:scene-time
           #:act #:act-name #:act-down #:act-x #:act-y))
(in-package #:lge2/wire/scene)

(defframe config ()
  (width :int)
  (height :int)
  (clear :vector)
  (program :string)
  (shape :string))

(defframe scene ()
  (quads :f32-blob)
  (count :int)
  (time :float))

(defframe act (:from :client)
  (name :string)
  (down :bool)
  (x :float)
  (y :float))
