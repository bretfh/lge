(defpackage #:lisp-graphics/serve/tcp
  (:use #:cl)
  (:local-nicknames (#:fault #:lisp-graphics/run/fault))
  (:export #:tune #:*unsent* #:*user-timeout-ms* #:bound-stall #:abort-write #:raw-socket))
(in-package #:lisp-graphics/serve/tcp)

(defun tune (env)
  "TCP_NODELAY on the connection this websocket rides.

NOTHING BELOW THIS ENGINE SETS IT -- not hunchentoot, not clack, not
websocket-driver -- so an accepted socket runs with Nagle on, and Nagle holds a
small write back while an earlier one is unacknowledged. What this engine
writes is small and continuous: a view frame of two hundred bytes on every
tick, which under Nagle waits for the client's acknowledgement of the last one
before it leaves, up to a round trip. The look a player sends and the view that
comes back are the whole of what a mouse feels, and a round trip added to
every one of them is the lag that was reported. Failing to set it is a fault,
printed, because the default is silent and looks like a slow network."
  (fault:attempt
   (lambda ()
     (let* ((io (getf env :clack.io))
            (sock (and io (clack.handler.hunchentoot::client-socket io)))
            (raw (and sock (usocket:socket sock))))
       (when raw
         (setf (sb-bsd-sockets:sockopt-tcp-nodelay raw) t)
         (unless (sb-bsd-sockets:sockopt-tcp-nodelay raw)
           (error "TCP_NODELAY did not take on the accepted socket"))
         (%low-water raw)
         (bound-stall raw))))
   "setting TCP_NODELAY"))

(defparameter *unsent* 16384)

(defun %low-water (raw)
  #+linux
  (sb-alien:with-alien ((value sb-alien:int *unsent*))
    (unless (zerop (sb-alien:alien-funcall
                    (sb-alien:extern-alien "setsockopt"
                                           (function sb-alien:int sb-alien:int sb-alien:int sb-alien:int
                                                     (* t) sb-alien:unsigned))
                    (sb-bsd-sockets:socket-file-descriptor raw) 6 25
                    (sb-alien:addr value) 4))
      (error "TCP_NOTSENT_LOWAT did not take on the accepted socket"))))

(defparameter *user-timeout-ms* 15000
  "Linux TCP deadline for unacknowledged data or data held by a zero window.
Inbound application pings do not reset this outbound progress deadline.")

(defun raw-socket (websocket)
  (when websocket
    (let* ((io (websocket-driver.ws.base:socket websocket))
           (socket (clack.handler.hunchentoot::client-socket io)))
      (and socket (usocket:socket socket)))))

(defun bound-stall (raw)
  #+linux
  (sb-alien:with-alien ((value sb-alien:int *user-timeout-ms*))
    (unless (zerop (sb-alien:alien-funcall
                    (sb-alien:extern-alien "setsockopt"
                     (function sb-alien:int sb-alien:int sb-alien:int sb-alien:int
                               (* t) sb-alien:unsigned))
                    (sb-bsd-sockets:socket-file-descriptor raw) 6 18
                    (sb-alien:addr value) 4))
      (error "TCP_USER_TIMEOUT did not take on the accepted socket"))))

(defun abort-write (websocket)
  "Wake blocked I/O without acquiring Clack's writer lock or flushing bytes.
A graceful WebSocket close writes on that same stream and can itself block."
  (let ((raw (raw-socket websocket)))
    (when raw (sb-bsd-sockets:socket-shutdown raw :direction :io))))
