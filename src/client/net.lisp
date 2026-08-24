(defpackage #:lge2/client/net
  (:use #:cl #:jscl/ffi #:lge2/wire/frame)
  (:import-from #:lge2/client/js #:say #:complain)
  (:import-from #:lge2/wire/handshake #:hello #:welcome-schema #:fault-about
                #:fault-detail)
  (:export #:connect #:on #:send #:socket #:connected-p #:*url* #:url))
(in-package #:lge2/client/net)

(defvar *socket* nil)
(defvar *handlers* '())
(defvar *connected* nil)
(defvar *url* nil)

(defun url ()
  "The socket this page came from. Derived rather than configured: a bundle with
a host written into it is a bundle that only works on one machine."
  (or *url*
      (let* ((loc #j:window:location)
             (protocol (clstring (oget loc "protocol")))
             (host (clstring (oget loc "host"))))
        (concatenate 'string (if (string= "https:" protocol) "wss://" "ws://")
                     host "/"))))

(defun socket () *socket*)

(defun connected-p () *connected*)

(defun on (type function)
  "Say what to do with a frame of TYPE. FUNCTION takes the parsed frame."
  (setf *handlers* (cons (cons type function)
                         (remove type *handlers* :key #'car :test #'string=)))
  type)

(defun send (frame)
  (when *connected*
    ((oget *socket* "send") (#j:JSON:stringify frame))))

(defun %welcome (parsed)
  (let ((theirs (welcome-schema parsed))
        (ours (schema-hash)))
    (send (hello :schema ours))
    (unless (eql theirs ours)
      (complain (concatenate 'string
                             "this bundle is schema " (clstring (#j:String ours))
                             " and the server is " (clstring (#j:String theirs))
                             "; run make client")))))

(defun %fault (parsed)
  (complain (concatenate 'string (fault-about parsed) ": " (fault-detail parsed))))

(defun %deliver (text)
  (let* ((parsed (#j:JSON:parse text))
         (type (frame-type parsed)))
    (cond ((absent-p type) (complain "a frame arrived with no type"))
          ((string= type "welcome") (%welcome parsed))
          ((string= type "fault") (%fault parsed))
          (t (let ((handler (assoc type *handlers* :test #'string=)))
               (if handler
                   (funcall (cdr handler) parsed)
                   (say (concatenate 'string "nothing handles a frame of type "
                                     type))))))))

(defun connect ()
  (let ((socket (new #j:WebSocket (jsstring (url)))))
    (say (concatenate 'string "socket to " (url)))
    (setf *socket* socket)
    (setf (oget socket "onopen")
          (lambda (event)
            (declare (ignore event))
            (setf *connected* t)
            (say "socket open")))
    (setf (oget socket "onclose")
          (lambda (event)
            (declare (ignore event))
            (setf *connected* nil)
            (say "socket closed")))
    (setf (oget socket "onmessage")
          (lambda (event)
            (handler-case (%deliver (oget event "data"))
              (error (e)
                (complain (concatenate 'string "a frame threw: "
                                       (princ-to-string e)))))))
    socket))
