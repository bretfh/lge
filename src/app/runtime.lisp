(defpackage #:lisp-graphics/app/runtime
  (:use #:cl)
  (:export #:pending-p #:now #:initial-bindings #:capture-bindings #:make-host #:start #:activate #:present #:close-host #:quiesce #:register-local #:submit
           #:contributions #:emit #:events #:backend #:local #:key-code #:resize
           #:*viewer* #:from-viewer #:resource-changed #:driver #:running-p #:node-key))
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

(defvar *viewer* nil)
(defstruct (input (:constructor from-viewer (viewer event))) viewer event)
