(defpackage #:lisp-graphics/app/runtime
  (:use #:cl)
  (:export #:pending-p #:now #:initial-bindings #:capture-bindings #:make-host #:start #:activate #:present #:close-host #:quiesce #:register-local #:submit
           #:contributions #:emit #:events #:backend #:local #:resize
           #:*viewer* #:*frame* #:from-viewer #:viewer-change #:new-viewer #:controls #:private-output #:audience
           #:viewer-events #:require-viewer #:resource-changed #:driver #:running-p #:node-key #:*embed*))
(in-package #:lisp-graphics/app/runtime)

(defgeneric make-host (root width height))
(defgeneric initial-bindings (root)
  (:documentation "Special variable bindings for older simulations. New code can store state on the root.")
  (:method (root) (declare (ignore root)) nil))
(defgeneric start (backend host options))
(defgeneric activate (backend host) (:method (backend host) (declare (ignore backend host))))
(defgeneric present (backend host))
(defgeneric quiesce (backend host) (:method (backend host) (declare (ignore backend host))))
(defgeneric close-host (backend host))

(defgeneric audience (event)
  (:documentation "Session-local viewer number for a private event, or NIL for shared delivery.")
  (:method (event) (declare (ignore event)) nil))
(defvar *embed* nil)
(defvar *viewer* nil)
(defvar *frame* nil "The number of the frame the viewer saw when making the current event, or NIL when it is the last one drawn.")
(defstruct (input (:constructor from-viewer (viewer event &optional frame))
                  (:constructor viewer-change (viewer event &aux (lifecycle-p t))))
  viewer event frame lifecycle-p)
