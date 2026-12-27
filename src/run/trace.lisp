(defpackage #:lisp-graphics/run/trace
  (:use #:cl)
  (:documentation "Nested timed spans, for a picture of where a tick and a frame go.")
  (:export #:*on* #:span #:spans-since #:now #:clear #:keep #:+size+ #:*observer*))
(in-package #:lisp-graphics/run/trace)

(defvar *on* nil)
(defvar *observer* nil
  "A dynamically scoped function of a span name and a thunk. Call the
thunk once and preserve its values. Independent of the global trace ring.")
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
  #+miser (floor (* (get-internal-real-time) 1000000) internal-time-units-per-second)
  #+sbcl
  (multiple-value-bind (seconds nanos) (sb-unix:clock-gettime sb-unix:clock-monotonic)
    (+ (* seconds 1000000) (floor nanos 1000))))

(defun keep (name lane start end depth)
  "Record a span. ATOMIC-INCF returns the previous count, already zero based."
  (let* ((ring *ring*)
         (k (mod (lisp-graphics/implementation:atomic-incf (car (ring-at ring))) +size+)))
    (setf (svref (ring-names ring) k) name
          (svref (ring-lanes ring) k) lane
          (aref (ring-starts ring) k) start
          (aref (ring-ends ring) k) end
          (aref (ring-depths ring) k) depth)
    name))

(defun %span (name thunk)
  (let ((start (now))
        (depth *depth*))
    (multiple-value-prog1 (let ((*depth* (1+ depth)))
                            (if *observer* (funcall *observer* name thunk) (funcall thunk)))
      (keep name (lisp-graphics/implementation:thread-name lisp-graphics/implementation:*current-thread*) start (now) depth))))

(defmacro span ((name) &body body)
  (let ((work (gensym)))
    `(flet ((,work () ,@body))
       (declare (dynamic-extent #',work))
       (cond (*on* (%span ,name #',work))
             (*observer* (funcall *observer* ,name #',work))
             (t (,work))))))

(defun clear ()
  (setf *ring* (%ring)))

(defun spans-since (since)
  (let* ((ring *ring*)
         (end (car (ring-at ring)))
         (out '()))
    (loop for index from (max 0 (- end +size+)) below end for k = (mod index +size+) do
      (when (and (svref (ring-names ring) k) (>= (aref (ring-starts ring) k) since))
        (push (list (svref (ring-names ring) k) (svref (ring-lanes ring) k)
                    (aref (ring-starts ring) k) (aref (ring-ends ring) k) (aref (ring-depths ring) k))
              out))
      finally (return (nreverse out)))))
