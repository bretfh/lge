(defpackage #:lisp-graphics/wire/scene
  (:use #:cl #:lisp-graphics/wire/frame)
  (:documentation "The sprite path's two frames, and the one a client sends when
something was pressed.

AN ACT CARRIES BOTH THE KEY AND WHAT IT MEANT, and dropping either would cost
something. ACTION is what the client resolved the code to through the map
LISP-GRAPHICS/WIRE/KEYMAP carries, and it is what a game dispatches on: a game that
compares a code to \"KeyW\" is a game that cannot be rebound without being
edited, which is the whole reason the keymap frame exists. NAME is the raw
event.code and it stays, because a rebinding screen has to print the key the
player just pressed, a text field needs the key and not a verb, and a game that
wants the physical key must not have to guess it back from an action.

A KEY NOBODY BOUND SENDS ITS CODE WITH NO ACTION rather than being swallowed.
The client cannot know whether an unbound key mattered, and a frame that never
arrives is not something a game can decide about.

X and Y are the pointer's, in canvas pixels, and are zero for a key.")
  (:export #:config #:config-width #:config-height #:config-clear #:config-program #:config-shape
           #:scene #:scene-packed #:scene-tint #:scene-count #:scene-time
           #:quantise #:+angle-scale+
           #:act #:act-name #:act-action #:act-down #:act-x #:act-y #:act-seq
           #:+config-key+))
(in-package #:lisp-graphics/wire/scene)

(defparameter +angle-scale+ lisp-graphics/shared/scalar:+angle-scale+
  "Radians to sixteen bits: 65536 / two pi, near enough. A tenth of a degree of
resolution, which is finer than a triangle seven pixels across can show.")

(defparameter +config-key+ "config"
  "The one slot a client holds the sprite path's canvas description in.

The sprite path has one canvas, one clear colour, one program and one shape, and
CONFIG carries all four together.")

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
  (action :string)
  (down :bool)
  (x :float)
  (y :float)
  (seq :int))
