(defpackage #:lisp-graphics/wire/page
  (:use #:cl #:lisp-graphics/wire/frame)
  (:export #:navigate #:navigate-url #:navigate-how #:navigate-confirm
           #:layer #:layer-name #:layer-html #:layer-css #:layer-key
           #:+where+ #:+press+ #:+size+))
(in-package #:lisp-graphics/wire/page)

(defparameter +where+ "where")
(defparameter +press+ "press")
(defparameter +size+ "size")

(defun layer-key (name) (concatenate 'string "layer:" name))

(defframe navigate ()
  (url :string)
  (how :string)
  (confirm :string))

(defframe layer ()
  (name :string)
  (html :string)
  (css :string))
