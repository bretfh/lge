(defpackage #:lge2/run/trace
  (:use #:cl)
  (:documentation "Nested timed spans, for a picture of where a tick and a frame go.")
  (:export #:*on* #:span #:spans-since #:now #:clear #:keep #:+size+))
(in-package #:lge2/run/trace)

(defvar *on* nil)
(defvar *depth* 0)

(defparameter +size+ 262144)

(defstruct (ring (:constructor %ring ()))
  (at (list 0))
  (names (make-array +size+ :initial-element nil))
  (lanes (make-array +size+ :initial-element nil))
  (starts (make-array +size+ :element-type 'fixnum :initial-element 0))
  (ends (make-array +size+ :element-type 'fixnum :initial-element 0))
  (depths (make-array +size+ :element-type 'fixnum :initial-element 0)))

(defvar *ring* (%ring))

(declaim (inline now))
(defun now ()
  (multiple-value-bind (seconds nanos) (sb-unix:clock-gettime sb-unix:clock-monotonic)
    (+ (* seconds 1000000) (floor nanos 1000))))

(defun keep (name lane start end depth)
  (let* ((ring *ring*)
         (k (mod (1- (sb-ext:atomic-incf (car (ring-at ring)))) +size+)))
    (setf (svref (ring-names ring) k) name
          (svref (ring-lanes ring) k) lane
          (aref (ring-starts ring) k) start
          (aref (ring-ends ring) k) end
          (aref (ring-depths ring) k) depth)
    name))

(defun %span (name thunk)
  (let ((start (now))
        (depth *depth*))
    (multiple-value-prog1 (let ((*depth* (1+ depth))) (funcall thunk))
      (keep name (sb-thread:thread-name sb-thread:*current-thread*) start (now) depth))))

(defmacro span ((name) &body body)
  `(if *on*
       (%span ,name (lambda () ,@body))
       (progn ,@body)))

(defun clear ()
  (setf *ring* (%ring)))

(defun spans-since (since)
  (let* ((ring *ring*)
         (n (min +size+ (car (ring-at ring))))
         (out '()))
    (dotimes (k n (nreverse out))
      (when (and (svref (ring-names ring) k) (>= (aref (ring-starts ring) k) since))
        (push (list (svref (ring-names ring) k) (svref (ring-lanes ring) k)
                    (aref (ring-starts ring) k) (aref (ring-ends ring) k) (aref (ring-depths ring) k))
              out)))))
