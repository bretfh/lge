(defpackage #:lisp-graphics/run/phase
  (:use #:cl)
  (:export #:*on* #:*depth* #:say #:with-phase))

(in-package #:lisp-graphics/run/phase)

(defvar *on* t)

(defvar *depth* 0)

(defun %indent ()
  (make-string (* 2 *depth*) :initial-element #\Space))

(defun say (fmt &rest args)
  (when *on*
    (format t "~&; ~a~?~%" (%indent) fmt args)
    (finish-output)))

(defun %begin (label)
  (when *on*
    (format t "~&; ~a~a ...~%" (%indent) label)
    (finish-output)))

(defun %end (label seconds)
  (when *on*
    (format t "~&; ~a~a ~,2fs~%" (%indent) label seconds)
    (finish-output)))

(defmacro with-phase ((fmt &rest args) &body body)
  (let ((label (gensym "LABEL")) (began (gensym "BEGAN")))
    `(let ((,label (format nil ,fmt ,@args))
           (,began (get-internal-real-time)))
       (%begin ,label)
       (multiple-value-prog1 (let ((*depth* (1+ *depth*))) ,@body)
         (%end ,label (/ (- (get-internal-real-time) ,began)
                         internal-time-units-per-second))))))
