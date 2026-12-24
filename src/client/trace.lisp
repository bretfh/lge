(defpackage #:lisp-graphics/client/trace
  (:use #:cl #:jscl/ffi)
  (:documentation "The page's half of a trace: spans kept while the server asks.")
  (:export #:*on* #:span #:*names* #:*data* #:begin))
(in-package #:lisp-graphics/client/trace)

(defvar *on* nil)
(defvar *depth* 0)
(defvar *names* (new #j:Array))
(defvar *data* (new #j:Array))

(defparameter +cap+ 200000)

(defun %now () ((oget #j:performance "now")))

(defun %span (name thunk)
  (let ((start (%now))
        (depth *depth*))
    (multiple-value-prog1 (let ((*depth* (+ depth 1))) (funcall thunk))
      (when (< (oget *names* "length") +cap+)
        ((oget *names* "push") (if (stringp name) (jsstring name) name))
        ((oget *data* "push") start (%now) depth)))))

(defmacro span ((name) &body body)
  `(if *on*
       (%span ,name (lambda () ,@body))
       (progn ,@body)))

(defun begin ()
  (setf *names* (new #j:Array)
        *data* (new #j:Array)
        *on* t))
