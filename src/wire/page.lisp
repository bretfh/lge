(defpackage #:lge2/wire/page
  (:use #:cl #:lge2/wire/frame)
  (:export #:navigate #:navigate-url #:navigate-how #:navigate-confirm
           #:+where+))
(in-package #:lge2/wire/page)

(defparameter +where+ "where")

(defframe navigate ()
  (url :string)
  (how :string)
  (confirm :string))
