(defpackage #:lge2/serve/relay
  (:use #:cl)
  (:local-nicknames (#:d #:lge2/data)
                    (#:fault #:lge2/run/fault)
                    (#:sock #:lge2/serve/socket)
                    (#:wsd #:websocket-driver))
  (:documentation "SLY on one side, the browser's JSCL image on the other.

    emacs --tcp 4010--> this --ws /slynk--> jscl in the browser

Slynk's wire format is a six hex digit length prefix and a body; a websocket is
already message oriented, so the prefix comes off going out and goes back on
coming in. The prefix counts OCTETS of the UTF-8 body and not characters, and
everything here is byte oriented for that reason: doing character I/O against a
byte-counted protocol desynchronises the stream on the first non-ASCII packet
and drops the SLY connection at a random later moment.

What it buys is the other half of this engine's liveness. A shader or a number
is a redefinition and a resend; with this, so is a client FUNCTION. Compiling
the client is then only for a cold start, a new file, or a change to the shape
of a frame.

It is an unauthenticated eval endpoint, so it is off unless started and it
refuses anything that is not loopback.")
  (:export #:start #:stop #:running-p #:route #:*port* #:*only-loopback*))
(in-package #:lge2/serve/relay)

(defvar *port* 4010)
(defvar *only-loopback* t
  "Refuse a browser whose socket did not come from this machine.

The TCP half binds to 127.0.0.1 and tunnels over ssh, but the websocket half
rides the same port the game is served on, so tunnelling the TCP side does not
close the browser side. Turning this off publishes an eval endpoint.")
(defvar *browser* (d:box nil))
(defvar *stream* (d:box nil))
(defvar *server* (d:box nil))
(defvar *thread* (d:box nil))

(defun running-p ()
  (and (d:held *thread*) t))

(defun read-packet (stream)
  "One Slynk packet from STREAM, as a string."
  (let ((header (make-array 6 :element-type '(unsigned-byte 8))))
    (when (< (read-sequence header stream) 6)
      (error "end of file reading a slynk header"))
    (let* ((size (parse-integer (sb-ext:octets-to-string header
                                                         :external-format :latin-1)
                                :radix 16))
           (body (make-array size :element-type '(unsigned-byte 8))))
      (when (< (read-sequence body stream) size)
        (error "end of file reading a slynk body"))
      (sb-ext:octets-to-string body :external-format :utf-8))))

(defun write-packet (stream body)
  (let* ((octets (sb-ext:string-to-octets body :external-format :utf-8))
         (header (sb-ext:string-to-octets (format nil "~6,'0x" (length octets))
                                          :external-format :latin-1)))
    (write-sequence header stream)
    (write-sequence octets stream)
    (finish-output stream)))

(defun loopback-p (env)
  (let ((from (getf env :remote-addr)))
    (or (null from)
        (string= from "127.0.0.1")
        (string= from "::1")
        (string= from "0:0:0:0:0:0:0:1"))))

(defun %attach (socket)
  (d:put! *browser* socket)
  (format t "~&; slynk: the browser is here~%"))

(defun %detach ()
  (d:put! *browser* nil)
  (format t "~&; slynk: the browser is gone~%"))

(defun %to-sly (body)
  (let ((stream (d:held *stream*)))
    (when stream
      (fault:attempt (lambda () (write-packet stream body))
                     "writing a slynk packet to sly"))))

(defun handle (env)
  "The websocket half. Answers NIL for anything that is not the relay's own
route, so it can sit in SOCK:*EXTRA-ROUTES* and decline."
  (let ((socket (wsd:make-server env)))
    (wsd:on :open socket (lambda () (%attach socket)))
    (wsd:on :message socket #'%to-sly)
    (wsd:on :close socket (lambda (&key code reason)
                            (declare (ignore code reason))
                            (%detach)))
    (lambda (responder)
      (declare (ignore responder))
      (wsd:start-connection socket))))

(defun route (env path)
  "SOCK:*EXTRA-ROUTES* entry. Declines unless this is a websocket asking for
/slynk, and refuses one that did not come from this machine."
  (when (and (string= path "/slynk") (wsd:websocket-p env))
    (cond ((and *only-loopback* (not (loopback-p env)))
           (format t "~&; slynk: refused ~a, which is not loopback~%"
                   (getf env :remote-addr))
           (list 403 '(:content-type "text/plain") (list "not from here")))
          (t (handle env)))))

(defun %from-sly (stream)
  (let ((body (read-packet stream))
        (socket (d:held *browser*)))
    (if socket
        (fault:attempt (lambda () (wsd:send socket body))
                       "sending a slynk packet to the browser")
        (format t "~&; slynk: no browser, dropping ~a~%"
                (subseq body 0 (min 60 (length body)))))))

(defun %serve-sly (client)
  "Pump one SLY connection until it goes.

A new connection does not close the old stream. Closing another thread's file
descriptor while that thread sits in select gives a bad-file-descriptor error
rather than a clean end of file; the old pump leaves on its own when SLY drops
it. On the way out the stream is cleared only if it is still this one, which is
a compare-and-swap because a newer connection may already have replaced it."
  (let ((stream (usocket:socket-stream client)))
    (d:put! *stream* stream)
    (format t "~&; slynk: sly is here~%")
    (unwind-protect
         (loop (handler-case (%from-sly stream)
                 (end-of-file ()
                   (format t "~&; slynk: sly is gone~%")
                   (return))
                 (error (e)
                   (format t "~&; slynk: reading from sly: ~a~%" e)
                   (return))))
      (d:cas *stream* stream nil)
      (fault:attempt (lambda () (usocket:socket-close client))
                     "closing a sly connection"))))

(defun %accept (listener)
  (loop (let ((client (usocket:socket-accept listener)))
          (bordeaux-threads:make-thread (lambda () (%serve-sly client))
                                        :name "lge2 slynk sly"))))

(defun start (&key (port *port*))
  "Listen for SLY, and take the /slynk route.

Not started by the engine. A relay nobody asked for is an eval endpoint nobody
asked for."
  (when (running-p)
    (format t "~&; slynk: already running~%")
    (return-from start nil))
  (pushnew #'route sock:*extra-routes*)
  (let ((listener (usocket:socket-listen "127.0.0.1" port
                                         :reuse-address t
                                         :element-type '(unsigned-byte 8))))
    (d:put! *server* listener)
    (d:put! *thread*
            (bordeaux-threads:make-thread
             (lambda ()
               (unwind-protect (%accept listener)
                 (fault:attempt (lambda () (usocket:socket-close listener))
                                "closing the slynk listener")
                 (d:put! *server* nil)
                 (d:put! *thread* nil)))
             :name "lge2 slynk listener")))
  (format t "~&; slynk: sly on ~a, browser on /slynk~%" port)
  t)

(defun stop ()
  (setf sock:*extra-routes* (remove #'route sock:*extra-routes*))
  (let ((listener (d:held *server*)))
    (when listener
      (fault:attempt (lambda () (usocket:socket-close listener))
                     "closing the slynk listener")))
  (d:put! *server* nil)
  (d:put! *thread* nil)
  (d:put! *browser* nil)
  (d:put! *stream* nil)
  (format t "~&; slynk: stopped~%")
  t)
