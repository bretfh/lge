(defpackage #:lisp-graphics/wire/carry
  (:use #:cl #:lisp-graphics/wire/frame)
  (:export #:carry #:carry-live #:carry-x #:carry-y #:carry-z
           #:carry-heading #:carry-body #:carry-run #:carry-back #:carry-turn #:carry-follows
           #:carry-aloft #:carry-vy #:carry-floor #:carry-jump #:carry-gravity
           #:carry-keys #:carry-places #:+carry-key+ #:+xz+ #:+y+ #:+yaw+))
(in-package #:lisp-graphics/wire/carry)

(defparameter +carry-key+ "carry")
(defparameter +xz+ 1)
(defparameter +y+ 2)
(defparameter +yaw+ 4)

(defframe carry ()
  (live :bool)
  (x :float) (y :float) (z :float)
  (heading :float) (body :float)
  (run :float) (back :float) (turn :float) (follows :bool)
  (aloft :bool) (vy :float) (floor :float) (jump :float) (gravity :float)
  (keys :vector) (places :vector))
