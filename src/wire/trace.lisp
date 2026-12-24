(defpackage #:lisp-graphics/wire/trace
  (:use #:cl #:lisp-graphics/wire/frame)
  (:documentation "Tracing switched on and off on a page, and the page's spans coming home.")
  (:export #:tracing #:tracing-on #:spans #:spans-names #:spans-data #:spans-now #:spans-rtt
           #:+tracing-key+))
(in-package #:lisp-graphics/wire/trace)

(defparameter +tracing-key+ "tracing")

(defframe tracing ()
  (on :bool))

(defframe spans (:from :client)
  (names :vector)
  (data :vector)
  (now :float)
  (rtt :float))
