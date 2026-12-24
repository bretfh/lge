(defpackage #:lisp-graphics/wire/shaders
  (:use #:cl #:lisp-graphics/wire/frame)
  (:export #:shaders #:shaders-programs #:+shaders-key+))
(in-package #:lisp-graphics/wire/shaders)

(defparameter +shaders-key+ "shaders"
  "The one slot a client holds every program in.

Whole and not per program, because the frame is: ACCEPT-SHADERS is handed the
table and compiles what is in it, so what a client is holding after one is the
whole set and not a set with one entry replaced.")

(defframe shaders ()
  (programs :raw))
