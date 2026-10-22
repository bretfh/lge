(defpackage #:lge2/wire/page
  (:use #:cl #:lge2/wire/frame)
  (:export #:navigate #:navigate-url #:navigate-how #:navigate-confirm
           #:layer #:layer-name #:layer-html #:layer-css #:layer-key
           #:+where+ #:+press+ #:+size+))
(in-package #:lge2/wire/page)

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
