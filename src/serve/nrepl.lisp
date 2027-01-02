(defpackage #:lisp-graphics/serve/nrepl
  (:use #:cl)
  (:documentation "Opt-in nREPL access to this image on loopback. Clients can evaluate arbitrary Lisp.")
  (:local-nicknames (#:fault #:lisp-graphics/run/fault))
  (:export #:start #:stop #:running-p #:*port*))
(in-package #:lisp-graphics/serve/nrepl)

(defconstant +i+ (char-code #\i))
(defconstant +l+ (char-code #\l))
(defconstant +d+ (char-code #\d))
(defconstant +e+ (char-code #\e))
(defconstant +colon+ (char-code #\:))
(defconstant +minus+ (char-code #\-))
(defconstant +zero+ (char-code #\0))
(defconstant +nine+ (char-code #\9))

(defstruct (rdr (:constructor %rdr (stream))) stream peeked)

(defun %peek (r) (or (rdr-peeked r) (setf (rdr-peeked r) (read-byte (rdr-stream r)))))
(defun %take (r) (let ((b (%peek r))) (setf (rdr-peeked r) nil) b))

(defun %decode-int (r)
  (let ((neg nil) (n 0))
    (loop (let ((b (%take r)))
            (cond ((= b +e+) (return (if neg (- n) n)))
                  ((= b +minus+) (setf neg t))
                  (t (setf n (+ (* n 10) (- b +zero+)))))))))

(defun %decode-string-body (r b0)
  (let ((n (- b0 +zero+)))
    (loop (let ((b (%take r)))
            (when (= b +colon+) (return))
            (setf n (+ (* n 10) (- b +zero+)))))
    (let ((body (make-array n :element-type '(unsigned-byte 8))))
      (unless (= n (read-sequence body (rdr-stream r)))
        (error 'end-of-file :stream (rdr-stream r)))
      (sb-ext:octets-to-string body :external-format :utf-8))))

(defun %decode-list (r)
  (let ((acc '()))
    (loop (if (= (%peek r) +e+)
              (progn (%take r) (return (nreverse acc)))
              (push (%decode r) acc)))))

(defun %decode-dict (r)
  (let ((acc '()))
    (loop (if (= (%peek r) +e+)
              (progn (%take r) (return (nreverse acc)))
              (let* ((k (%decode r)) (v (%decode r)))
                (push (cons k v) acc))))))

(defun %decode (r)
  (let ((b (%take r)))
    (cond ((= b +i+) (%decode-int r))
          ((= b +l+) (%decode-list r))
          ((= b +d+) (%decode-dict r))
          ((<= +zero+ b +nine+) (%decode-string-body r b))
          (t (error "bencode: bad tag byte ~d" b)))))

(defun read-message (stream) (%decode (%rdr stream)))

(defun %write-int (stream n)
  (write-sequence (sb-ext:string-to-octets (format nil "i~de" n) :external-format :latin-1) stream))

(defun %write-str (stream s)
  (let ((oct (sb-ext:string-to-octets s :external-format :utf-8)))
    (write-sequence (sb-ext:string-to-octets (format nil "~d:" (length oct)) :external-format :latin-1) stream)
    (write-sequence oct stream)))

(defun %write-value (stream v)
  (cond ((integerp v) (%write-int stream v))
        ((stringp v) (%write-str stream v))
        ((hash-table-p v)
         (write-byte +d+ stream)
         (maphash (lambda (k val) (%write-str stream k) (%write-value stream val)) v)
         (write-byte +e+ stream))
        ((listp v)
         (write-byte +l+ stream)
         (dolist (x v) (%write-value stream x))
         (write-byte +e+ stream))
        (t (error "bencode: cannot encode ~s" v))))

(defun %msg (&rest kvs)
  (let ((h (make-hash-table :test 'equal)))
    (loop :for (k v) :on kvs :by #'cddr :do (setf (gethash k h) v))
    h))

(defun send (stream msg)
  (%write-value stream msg)
  (finish-output stream))

(defun %get (alist key &optional default)
  (let ((c (assoc key alist :test #'equal)))
    (if c (cdr c) default)))

(define-condition nrepl-interrupted (error) ()
  (:report "interrupted"))

(defstruct session
  (package (find-package :cl-user))
  (lock (bordeaux-threads:make-lock "lisp-graphics nrepl session")))

(defvar *sessions* (make-hash-table :test 'equal))
(defvar *sessions-lock* (bordeaux-threads:make-lock "lisp-graphics nrepl sessions"))
(defvar *session-counter* 0)

(defvar *running* (make-hash-table :test 'equal))
(defvar *running-lock* (bordeaux-threads:make-lock "lisp-graphics nrepl running"))

(defun %register-running (id thread)
  (when id
    (bordeaux-threads:with-lock-held (*running-lock*)
      (setf (gethash id *running*) thread))))

(defun %unregister-running (id)
  (when id
    (bordeaux-threads:with-lock-held (*running-lock*)
      (remhash id *running*))))

(defun %running-thread (id)
  (and id
       (bordeaux-threads:with-lock-held (*running-lock*)
         (gethash id *running*))))

(defun %new-session-id ()
  (format nil "~x-~x" (get-internal-real-time) (incf *session-counter*)))

(defun %session (id)
  (bordeaux-threads:with-lock-held (*sessions-lock*)
    (or (gethash id *sessions*)
        (when (and (<= (length id) 80) (uiop:string-prefix-p "lge-cli/" id))
          (setf (gethash id *sessions*) (make-session))))))

(defun %clone-session (from-id)
  (bordeaux-threads:with-lock-held (*sessions-lock*)
    (let* ((pkg (let ((s (and from-id (gethash from-id *sessions*))))
                  (if s (session-package s) (find-package :cl-user))))
           (id (%new-session-id)))
      (setf (gethash id *sessions*) (make-session :package pkg))
      id)))

(defun %close-session (id)
  (bordeaux-threads:with-lock-held (*sessions-lock*)
    (remhash id *sessions*)))

(defun %flush (emit text)
  (let ((s (get-output-stream-string text)))
    (when (plusp (length s)) (funcall emit "out" s))))

(defun %eval-code (session code emit)
  "Report reader and printer errors through the same terminal status as
evaluation errors so every request completes."
  (let ((*package* (session-package session))
        (eof (list nil))
        (text (make-string-output-stream)))
    (handler-case
        (let ((*standard-output* text) (*error-output* text)
              (*compile-print* nil) (*compile-verbose* nil))
          (with-input-from-string (in code)
            (loop for form = (read in nil eof)
                  until (eq form eof)
                  do (let ((value (handler-bind ((warning #'muffle-warning))
                                    (eval form))))
                       (setf (session-package session) *package*)
                       (%flush emit text)
                       (funcall emit "value" (prin1-to-string value)
                                      "ns" (package-name *package*)))
                  finally (return '("done")))))
      (nrepl-interrupted ()
        (setf (session-package session) *package*)
        (%flush emit text)
        (funcall emit "err" (format nil "interrupted~%"))
        '("interrupted" "done"))
      (serious-condition (c)
        (setf (session-package session) *package*)
        (%flush emit text)
        (funcall emit "err" (format nil "~a~%" c))
        '("eval-error" "done")))))

(defvar *listener* nil)
(defvar *lifecycle* (bordeaux-threads:make-lock "nrepl lifecycle"))
(defvar *clients* nil)

(defun %eval-body (session sess-id code emit listener)
  (bordeaux-threads:with-lock-held ((session-lock session))
    (bordeaux-threads:with-lock-held (*lifecycle*)
      (unless (eq listener *listener*) (return-from %eval-body))
      (%register-running sess-id (bordeaux-threads:current-thread)))
    (unwind-protect
         (flet ((reply (&rest fields)
                  (unless (bordeaux-threads:with-lock-held (*lifecycle*) (eq listener *listener*))
                    (throw '%abandon-eval nil))
                  (handler-case (apply emit fields)
                    (stream-error () (throw '%abandon-eval nil))
                    (usocket:socket-error () (throw '%abandon-eval nil)))))
           (reply "status" (%eval-code session code #'reply)))
      (%unregister-running sess-id))))

(defun %spawn-eval (session sess-id code emit listener)
  (bordeaux-threads:make-thread
   (lambda ()
     (catch '%abandon-eval
       (let ((sb-ext:*invoke-debugger-hook*
               (lambda (condition hook)
                 (declare (ignore hook))
                 (error "Debugger invoked: ~A" condition))))
         (fault:attempt (lambda () (%eval-body session sess-id code emit listener))
                        "nrepl eval"))))
   :name "lisp-graphics nrepl eval"))

(defun %handle-message (stream wlock msg listener)
  (let* ((op (%get msg "op"))
         (id (%get msg "id" "0"))
         (sess-id (%get msg "session")))
    (flet ((emit (&rest kvs)
             (bordeaux-threads:with-lock-held (wlock)
               (send stream
                     (apply #'%msg "id" id
                            (append (and sess-id (list "session" sess-id))
                                    kvs))))))
      (cond
        ((equal op "clone")
         (emit "new-session" (%clone-session sess-id) "status" (list "done")))
        ((equal op "close")
         (when sess-id (%close-session sess-id))
         (emit "status" (list "done")))
        ((equal op "describe")
         (emit "ops" (%msg "clone" (%msg) "eval" (%msg) "describe" (%msg)
                            "close" (%msg) "interrupt" (%msg))
               "versions" (%msg "lisp-graphics-nrepl" (%msg "major" 0 "minor" 1))
               "status" (list "done")))
        ((equal op "interrupt")
         (let ((thread (%running-thread sess-id)))
           (if thread
               (progn
                 (bordeaux-threads:interrupt-thread
                  thread (lambda () (error 'nrepl-interrupted)))
                 (emit "status" (list "done")))
               (emit "status" (list "session-idle" "done")))))
        ((equal op "eval")
         (let ((session (or (and sess-id (%session sess-id)) (make-session))))
           (%spawn-eval session sess-id (%get msg "code" "") #'emit listener)))
        (t (emit "status" (list "unknown-op" "done")))))))

(defvar *port* 4011 "Default TCP port for a local nREPL listener.")

(defun running-p ()
  "True while this image accepts nREPL clients."
  (bordeaux-threads:with-lock-held (*lifecycle*) (not (null *listener*))))

(defun %serve-one (client listener)
  (let ((stream (usocket:socket-stream client))
        (wlock (bordeaux-threads:make-lock "lisp-graphics nrepl conn write")))
    (unwind-protect
         (handler-case
             (loop for message = (read-message stream)
                   while (bordeaux-threads:with-lock-held (*lifecycle*) (eq listener *listener*))
                   do (%handle-message stream wlock message listener))
           (end-of-file ())
           (error (e) (when (running-p) (format *error-output* "~&nREPL client error: ~A~%" e))))
      (bordeaux-threads:with-lock-held (*lifecycle*) (setf *clients* (delete client *clients*)))
      (ignore-errors (usocket:socket-close client)))))

(defun %accept (listener)
  (loop while (bordeaux-threads:with-lock-held (*lifecycle*) (eq listener *listener*))
        when (usocket:wait-for-input listener :timeout .15 :ready-only t)
          do (bordeaux-threads:with-lock-held (*lifecycle*)
               (unless (eq listener *listener*) (return))
               (let ((client (usocket:socket-accept listener)))
                 (push client *clients*)
                 (bordeaux-threads:make-thread (lambda () (%serve-one client listener))
                                               :name "lisp-graphics nrepl connection")))))

(defun start (&key (port *port*))
  "Listen on 127.0.0.1 at PORT. Return T on startup, NIL if already running.
Any local process can evaluate code with your privileges. Use only on a trusted machine."
  (check-type port (integer 1 65535))
  (bordeaux-threads:with-lock-held (*lifecycle*)
    (when *listener* (return-from start nil))
    (let ((listener (usocket:socket-listen "127.0.0.1" port :reuse-address t :element-type '(unsigned-byte 8))))
      (setf *listener* listener)
      (bordeaux-threads:make-thread
       (lambda ()
         (unwind-protect
              (handler-case (%accept listener)
                (error (e) (when (eq listener *listener*) (format *error-output* "~&nREPL listener error: ~A~%" e))))
           (bordeaux-threads:with-lock-held (*lifecycle*)
             (when (eq listener *listener*)
               (setf *listener* nil)
               (ignore-errors (usocket:socket-close listener))))))
       :name "lisp-graphics nrepl listener")))
  (format *error-output* "~&nREPL listening on 127.0.0.1:~D. Local clients can evaluate Lisp.~%" port)
  t)

(defun stop ()
  "Stop accepting evaluations and disconnect clients. Session packages survive restart.
Already running forms can finish. Use interrupt before stopping to cancel one."
  (bordeaux-threads:with-lock-held (*lifecycle*)
    (when *listener*
      (let ((listener *listener*))
        (setf *listener* nil)
        (usocket:socket-close listener))
      (dolist (client *clients*) (ignore-errors (usocket:socket-shutdown client :io)))
      (setf *clients* nil)))
  t)
