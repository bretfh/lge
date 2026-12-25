(defpackage #:lisp-graphics/app
  (:use #:cl)
  (:local-nicknames (#:core #:lisp-graphics/core) (#:rt #:lisp-graphics/app/runtime))
  (:documentation "Launch one root factory. Bind actions in CORE:ENTER and submit output in CORE:RENDER.")
  (:export #:run #:stop #:post #:drive #:root #:context #:bind-action #:key-code #:key-name #:sample #:tick
           #:viewer #:viewer-id #:current-viewer #:viewers #:render-view #:viewer-joined #:viewer-left
           #:width #:height #:with-session #:elapsed #:dropped-time))
(in-package #:lisp-graphics/app)
(defstruct context
  "Host passed to portable scene methods. Its lifetime is one mount."
  session)
(defstruct (viewer (:constructor make-viewer (id width height controls)))
  "A local presentation of one simulation. Its ID is stable until departure."
  (id 0 :read-only t) width height controls output node)
(setf (documentation 'viewer-id 'function)
      "Return a number unique within this session. Reconnecting creates a new viewer.")
(defgeneric viewer-joined (root host viewer)
  (:documentation "Initialize player state after the viewer joins the mounted root.")
  (:method (root host viewer) (declare (ignore root host viewer))))
(defgeneric viewer-left (root host viewer)
  (:documentation "Release player state after held keys have been released.")
  (:method (root host viewer) (declare (ignore root host viewer))))
(defgeneric render-view (root host viewer)
  (:documentation "Submit private camera, draw, pose or material values for VIEWER.
Runs after shared rendering. Keep simulation changes in input and advance methods.")
  (:method (root host viewer) (declare (ignore root host viewer))))
(defun rt:controls (viewer) (and viewer (viewer-controls viewer)))
