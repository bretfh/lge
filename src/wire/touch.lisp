(defpackage #:lge2/wire/touch
  (:use #:cl #:lge2/wire/frame)
  (:export #:controls #:controls-items
           #:notice #:notice-text #:notice-seconds
           #:keep #:keep-name #:keep-value
           #:recall #:recall-name
           #:+touch+ #:+hidden+ #:+kept+ #:+recalled+))
(in-package #:lge2/wire/touch)

(defparameter +touch+ "touch")
(defparameter +hidden+ "hidden")
(defparameter +kept+ "kept")
(defparameter +recalled+ "recalled")

(defframe controls ()
  (items :raw))

(defframe notice ()
  (text :string)
  (seconds :float))

(defframe keep ()
  (name :string)
  (value :string))

(defframe recall ()
  (name :string))
