(defpackage #:lisp-graphics/serve/nrepl
  (:use #:cl)
  (:local-nicknames (#:d #:lisp-graphics/data)
                    (#:fault #:lisp-graphics/run/fault))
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
    (gethash id *sessions*)))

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

(defun %eval-body (session sess-id code emit)
  (bordeaux-threads:with-lock-held ((session-lock session))
    (%register-running sess-id (bordeaux-threads:current-thread))
    (unwind-protect
         (funcall emit "status" (%eval-code session code
                                            (lambda (&rest kvs) (apply emit kvs))))
      (%unregister-running sess-id))))

(defun %spawn-eval (session sess-id code emit)
  (bordeaux-threads:make-thread
   (lambda ()
     (catch '%abandon-eval
       (let ((*invoke-debugger-hook*
               (lambda (condition hook)
                 (declare (ignore hook))
                 (throw '%abandon-eval condition))))
         (fault:attempt (lambda () (%eval-body session sess-id code emit))
                        "nrepl eval"))))
   :name "lisp-graphics nrepl eval"))

(defun %handle-message (stream wlock msg)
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
           (%spawn-eval session sess-id (%get msg "code" "") #'emit)))
        (t (emit "status" (list "unknown-op" "done")))))))

(defvar *port* 4011)
(defvar *server* (d:box nil))
(defvar *thread* (d:box nil))

(defun running-p () (and (d:held *thread*) t))

(defun %serve-one (client)
  (let ((stream (usocket:socket-stream client))
        (wlock (bordeaux-threads:make-lock "lisp-graphics nrepl conn write")))
    (format t "~&; nrepl: client connected~%")
    (unwind-protect
         (loop (handler-case
                   (%handle-message stream wlock (read-message stream))
                 (end-of-file () (return))
                 (error (e)
                   (format t "~&; nrepl: ~a~%" e)
                   (return))))
      (fault:attempt (lambda () (usocket:socket-close client))
                     "closing an nrepl connection")
      (format t "~&; nrepl: client gone~%"))))

(defun %accept (listener)
  (loop (let ((client (usocket:socket-accept listener)))
          (bordeaux-threads:make-thread (lambda () (%serve-one client))
                                        :name "lisp-graphics nrepl connection"))))

(defun start (&key (port *port*))
  (when (running-p)
    (format t "~&; nrepl: already running~%")
    (return-from start nil))
  (let ((listener (usocket:socket-listen "127.0.0.1" port
                                         :reuse-address t
                                         :element-type '(unsigned-byte 8))))
    (d:put! *server* listener)
    (d:put! *thread*
            (bordeaux-threads:make-thread
             (lambda ()
               (unwind-protect (%accept listener)
                 (fault:attempt (lambda () (usocket:socket-close listener))
                                "closing the nrepl listener")
                 (d:put! *server* nil)
                 (d:put! *thread* nil)))
             :name "lisp-graphics nrepl listener")))
  (format t "~&; nrepl: listening on 127.0.0.1:~d~%" port)
  t)

(defun stop ()
  (let ((listener (d:held *server*)))
    (when listener
      (fault:attempt (lambda () (usocket:socket-close listener))
                     "closing the nrepl listener")))
  (d:put! *server* nil)
  (d:put! *thread* nil)
  (format t "~&; nrepl: stopped~%")
  t)
