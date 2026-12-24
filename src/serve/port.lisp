(defpackage #:lisp-graphics/serve/port
  (:use #:cl)
  (:documentation "Whether a port is answering, waited for and refused.")
  (:export #:*patience* #:accepting-p #:await #:refuse-a-taken-port))
(in-package #:lisp-graphics/serve/port)

(defparameter *patience* 5.0
  "Seconds to wait for the acceptor to come up before giving up on it.")

(defun accepting-p (port)
  (handler-case
      (let ((probe (usocket:socket-connect "127.0.0.1" port :timeout 0.2)))
        (usocket:socket-close probe)
        t)
    (error () nil)))

(defun await (port)
  "Block until PORT accepts a connection, or give up saying so.

CLACKUP ANSWERS BEFORE THE ACCEPTOR HAS BOUND. It starts a thread and returns,
so a STOP that follows closely enough reaches into a taskmaster whose process
slot is still unbound -- and that error is signalled in hunchentoot's own thread,
where no handler of ours can see it, which under --disable-debugger takes the
whole image down. A restart is exactly that sequence and that is how this was
found. Waiting here costs a few milliseconds once and makes stopping safe at any
moment afterwards."
  (let ((until (+ (get-internal-real-time)
                  (* *patience* internal-time-units-per-second))))
    (loop :until (accepting-p port)
          :do (when (> (get-internal-real-time) until)
                (error "the socket on ~a did not come up within ~a seconds"
                       port *patience*))
              (sleep 0.01))
    t))

(defun refuse-a-taken-port (port)
  "Refuse to start on a port something else is already listening on.

BECAUSE AWAIT CANNOT TELL WHOSE ACCEPTOR IT FOUND. It probes the port and stops
when something answers, and an image left running from an hour ago answers just
as well as the acceptor that was meant to come up -- so START printed the URL,
said which schema it was serving, and the browser was talking to the old image
the whole time. Every edit appeared to do nothing. Hunchentoot's own failure to
bind arrives on its thread, after the probe has already succeeded on somebody
else's socket, which is why this is a question worth asking before starting
rather than a condition to catch afterwards."
  (when (accepting-p port)
    (error "something is already listening on ~a, so this image would print a ~
            url it is not serving. Stop whatever holds the port first"
           port)))

