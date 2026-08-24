(defpackage #:lge2/run/fault
  (:use #:cl)
  (:local-nicknames (#:d #:lge2/data))
  (:documentation "Adapted from pine/src/run/fault.lisp, cut to what the engine
names: pine's version holds the faulting thread in its frames so a restart can
be taken from another image, and nothing here needs that. What is kept is the
rule. A fault is a value that was recorded, never a NIL that was returned.

Two places drop an error on the floor if nothing catches it, and both are why
ATTEMPT exists. Sento's wheel timer wraps every callback in a bare
IGNORE-ERRORS, so a throwing tick neither stops nor logs; and an actor's TELL
discards the handler error its mailbox caught.")
  (:export #:fault #:attempt #:report #:faults #:forget-faults
           #:condition-of #:label #:backtrace-of #:at-time
           #:*kept* #:*on-fault* #:*debugging* #:with-debugger))
(in-package #:lge2/run/fault)

(defvar *kept* 50)
(defvar *faults* (d:box nil))
(defvar *on-fault* nil)
(defvar *debugging* nil)

(defclass fault ()
  ((condition-of :initarg :condition :reader condition-of)
   (label :initarg :label :reader label :initform nil)
   (backtrace-of :initarg :backtrace :reader backtrace-of :initform "")
   (at-time :initform (get-universal-time) :reader at-time))
  (:documentation "Something that broke, and where. Kept so a tick that threw is
a thing you can look at afterwards rather than a frame that silently did not
happen."))

(defmethod print-object ((f fault) stream)
  (print-unreadable-object (f stream :type t)
    (format stream "~@[~a: ~]~a" (label f) (condition-of f))))

(defun faults ()
  (d:held *faults*))

(defun forget-faults ()
  (d:put! *faults* nil))

(defun %backtrace ()
  (handler-case
      (with-output-to-string (s) (sb-debug:print-backtrace :stream s :count 25))
    (error () "")))

(defun report (condition &optional label)
  "Keep a fault, with the backtrace of wherever the condition was signalled,
which is why callers run this under HANDLER-BIND and not HANDLER-CASE."
  (let ((f (make-instance 'fault :condition condition :label label
                                 :backtrace (%backtrace))))
    (d:swap! *faults*
             (lambda (all)
               (let ((next (cons f all)))
                 (if (> (length next) *kept*) (subseq next 0 *kept*) next))))
    (when *on-fault* (funcall *on-fault* f))
    (format *error-output* "~&; fault~@[ in ~a~]: ~a~%" label condition)
    f))

(defun attempt (thunk &optional label)
  "Run THUNK; a fault is kept and the thunk unwinds, and the caller carries on.

For a tick, a frame builder, or anything else whose failure must not take the
image with it. Not a way to make an error go away: what it caught is in FAULTS
and on the error stream. With the debugger on, nothing is caught at all.

The report happens in a HANDLER-BIND and the unwinding in a RETURN-FROM, and the
order is the whole point. A HANDLER-CASE nested inside the HANDLER-BIND is the
obvious way to write this and it is silently wrong: handlers run innermost
first, so the HANDLER-CASE transfers control before the reporting handler is
ever reached, and every fault is discarded by the machinery built to keep it."
  (if *debugging*
      (funcall thunk)
      (block attempting
        (handler-bind ((error (lambda (c)
                                (report c label)
                                (return-from attempting nil))))
          (funcall thunk)))))

(defmacro with-debugger (&body body)
  "Inside, a fault stops its thread where it happened instead of unwinding."
  `(let ((*debugging* t)) ,@body))
