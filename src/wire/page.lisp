(defpackage #:lisp-graphics/wire/page
  (:use #:cl #:lisp-graphics/wire/frame)
  (:export #:navigate #:navigate-url #:navigate-how #:navigate-confirm
           #:layer #:layer-name #:layer-html #:layer-css #:layer-key #:dom #:dom-nodes #:dom-gone #:dom-order #:dom-theme #:dom-focus
           #:letters #:letters-face #:letters-font #:letters-texts #:copy #:copy-text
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

(defframe dom ()
  (nodes :raw)
  (gone :raw)
  (order :raw)
  (theme :string)
  (focus :int))

(defframe letters ()
  (face :string)
  (font :string)
  (texts :raw))

(defframe copy ()
  (text :string))

(defframe layer ()
  (name :string)
  (html :string)
  (css :string))
