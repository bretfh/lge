(defpackage #:lisp-graphics/wire/pointer
  (:use #:cl #:lisp-graphics/wire/frame)
  (:documentation "Browser pointer messages. Preserve the view package's public names.")
  (:import-from #:lisp-graphics/wire/view #:grab #:grab-lock #:look #:look-dx #:look-dy
                #:look-buttons #:look-seq))
(in-package #:lisp-graphics/wire/pointer)

(defframe grab ()
  (lock :bool))

(defframe look (:from :client)
  (dx :float)
  (dy :float)
  (buttons :int)
  (seq :int))
