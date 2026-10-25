(defpackage #:lge2/serve/socket
  (:use #:cl)
  (:local-nicknames (#:d #:lge2/data)
                    (#:route #:lge2/serve/route)
                    (#:port #:lge2/serve/port)
                    (#:meter #:lge2/serve/meter)
                    (#:echo #:lge2/serve/echo)
                    (#:fault #:lge2/run/fault)
                    (#:frame #:lge2/wire/frame)
                    (#:shake #:lge2/wire/handshake)
                    (#:probe #:lge2/wire/probe)
                    (#:page #:lge2/serve/page)
                    (#:build #:lge2/build/client)
                    (#:jzon #:com.inuoe.jzon)
                    (#:wsd #:websocket-driver))
  (:documentation "The socket, the client registry, and inbound dispatch.

Dispatch is a registry and not a COND. ON names a frame type and what to do with
it, so a game adds a verb without editing the engine, and asking what the server
understands is reading a table rather than reading a branch.")
  (:import-from #:lge2/serve/route
                #:*extra-routes* #:route #:unroute #:routes
                #:serve-bundle #:serve-bytes)
  (:export #:start #:stop #:on #:forget #:handlers #:*server*
           #:server #:clients #:client #:client-socket #:send #:send-to
           #:send-text-to #:broadcast #:client-id #:*port* #:*extra-routes*
           #:route #:unroute #:routes #:serve-bundle #:serve-bytes
           #:client-session #:client-drawing #:drawing-p
           #:*on-join* #:*on-leave* #:socket-of #:ids
           #:*max-clients* #:*idle-seconds* #:sweep-idle))
(in-package #:lge2/serve/socket)

(defvar *server* nil)
(defvar *port* 8080)
(defvar *max-clients* nil)
(defvar *idle-seconds* nil)
(defvar *handlers* (d:table))
(defvar *on-join* nil
  "Called with a session id once that client has answered the handshake and
agreed about the schema. Where a game sends whatever it wants a new arrival to
have. Not on open: a client that turns out to be built from other sources is
about to be dropped, and sending it a world first is work thrown away.")
(defvar *on-leave* nil
  "Called with a session id when that client goes.")

(defstruct (client (:constructor make-client (socket session)))
  socket
  (session "" :type string)
  (lock (bordeaux-threads:make-lock "lge2 socket"))
  (ready (bordeaux-threads:make-condition-variable))
  (queue '())
  (open t)
  (greeted nil)
  (seen 0)
  (drawing nil)
  (thread nil))

(defclass server ()
  ((handler :initform nil :accessor handler)
   (clients :initform (d:table) :reader clients))
  (:documentation "One running engine. CLIENTS is session id to CLIENT; being a
client is having a socket, and there is no second list to fall out of date."))

(defun on (type function)
  "Say what to do with an inbound frame of TYPE. FUNCTION takes the session id
and the parsed frame."
  (d:keep! *handlers* type function)
  type)

(defun forget (type)
  (d:drop! *handlers* type))

(defun handlers ()
  (d:all *handlers*))

(defun client-of (id &optional (server *server*))
  (and server (d:at (d:all (clients server)) id)))

(defun socket-of (id &optional (server *server*))
  (let ((c (client-of id server)))
    (and c (client-socket c))))

(defun ids (&optional (server *server*))
  (if server (d:keys (d:all (clients server))) '()))

(defun client-id ()
  (format nil "~36,8,'0r" (random (expt 36 8))))

(defun %drain (client)
  (loop
    (let ((batch nil))
      (bordeaux-threads:with-lock-held ((client-lock client))
        (loop :while (and (client-open client) (null (client-queue client)))
              :do (bordeaux-threads:condition-wait (client-ready client)
                                                   (client-lock client)))
        (setf batch (nreverse (client-queue client))
              (client-queue client) '()))
      (dolist (entry batch)
        (fault:attempt (lambda () (wsd:send (client-socket client) (cdr entry)))
                       "writing to a socket"))
      (unless (client-open client) (return)))))

(defun %writer (client id)
  (setf (client-thread client)
        (bordeaux-threads:make-thread
         (lambda () (%drain client))
         :name (format nil "lge2 writer ~a" id))))

(defun %write (client text &optional key)
  "Queue TEXT for the one thread that writes this socket.

Every socket has exactly one writer and it is never the caller. A websocket is a
byte stream with framing on it, so two threads writing the same socket interleave
and produce a frame that is not a frame; the peer's read side then goes quiet
with no error at either end, which reads exactly like a server that stopped
sending. A lock around the write is not enough, because the frame a caller hands
to websocket-driver is not written by the time the call returns. A tick
broadcasting while a join handler greets the same client is enough to do it, and
that is the ordinary case rather than a rare one."
  (meter:record (client-session client) text)
  (bordeaux-threads:with-lock-held ((client-lock client))
    (when key
      (setf (client-queue client) (delete key (client-queue client) :key #'car :test #'equal)))
    (push (cons key text) (client-queue client))
    (bordeaux-threads:condition-notify (client-ready client))))

(defun %shut (client)
  (bordeaux-threads:with-lock-held ((client-lock client))
    (setf (client-open client) nil)
    (bordeaux-threads:condition-notify (client-ready client))))

(defun send-to (id table &key (server *server*) key force)
  "One frame to one client, whether or not it can draw yet.

SERVER IS A KEYWORD AND USED TO BE AN OPTIONAL, because a lambda list with both
is a trap that compiles: (SEND-TO id frame :key \"x\") against (id table
&optional server &key ...) binds SERVER to :KEY and leaves a keyword with no
value. SBCL says so as a style warning and another lisp need not. Nothing passed
the server positionally, so nothing moved but the arity.

KEY is what this frame is on the client, and naming one lets the send be skipped
when that client is already holding exactly these bytes. Not naming one sends
every time. LGE2/SERVE/ECHO says why that is the default and what a key may be;
the short of it is that a key finer than the receiver's own slot is a lie.

THE GREETING GOES THROUGH HERE AND IS WHAT MAKES THE FIRST TICK FREE. A game that
greets and ticks with the same keys has the tick immediately after a greeting find
nothing changed, which is the case a new client used to pay for twice."
  (send-text-to id (jzon:stringify table) :server server :key key :force force))

(defun send-text-to (id text &key (server *server*) key force)
  "SEND-TO, handed the JSON already. What a per-client tick wants: a frame that
is the same for several clients is stringified once and compared per client,
which is the arrangement BROADCAST has always had and SEND-TO could not offer."
  (let ((client (client-of id server)))
    (when client
      (fault:attempt (lambda ()
                       (when (echo:sendp id key text force)
                         (%write client text key)))
                     "sending a frame"))))

(defun send (client table)
  (%write client (jzon:stringify table)))

(defun broadcast (table &key (server *server*) key force)
  "One frame to everyone who has drawn. Stringified once: the JSON is the same for
every socket, and building it per client is the commonest way a broadcast becomes
the expensive part of a tick.

STRINGIFIED ONCE AND COMPARED PER CLIENT, because what has already arrived is a
question about one client and not about the game. Two browsers that joined a
minute apart are holding different frames, and a broadcast that skipped for both
on the strength of one of them would leave the other drawing a stale picture.
KEY names what this frame is; without one it goes to everyone as it always did.

A CLIENT THAT CANNOT DRAW IS NOT EVERYONE, and this used to wait for the wrong
signal. It waited for GREETED, which is set when HELLO comes back and the schemas
agree -- and hello is sent before a program is compiled or a mesh uploaded, so
between it and the first drawn frame there is a client being broadcast at that
can do nothing with any of it.

MEASURED, BECAUSE THE FIRST GUESS WAS WRONG BY A FACTOR OF FIFTY. Reading the
connect bench, this looked like it was most of examples/flock's megabyte. It is
not: hello arrives after 54 bytes and ready after 20,263, so the window is four
frames and twenty kilobytes, and the megabyte behind it is flock broadcasting
twelve hundred boids at thirty a second to a page that can draw all of them. That
is the sprite path costing what it costs, and *SEND-EVERY* is the knob for it.
Twenty kilobytes a connection is still worth not sending, and greeted is still
the wrong question; the number is just smaller than it looked.

SEND-TO IS NOT GATED AND MUST NOT BE. The greeting is what lets a client start,
so it goes to a client that cannot yet draw by definition. A tick does not."
  (when server
    (let ((text (jzon:stringify table)))
      (d:do-map (id client (d:all (clients server)))
        (when (and (client-drawing client) (echo:sendp id key text force))
          (fault:attempt (lambda () (%write client text key)) "sending a frame"))))))

(defun drawing-p (id &optional (server *server*))
  "Whether the client called ID has said it has drawn a frame."
  (let ((client (and server (client-of id server))))
    (and client (client-drawing client) t)))

(defun %check-schema (client theirs)
  (let ((ours (frame:schema-hash)))
    (cond ((eql theirs ours) t)
          (t (send client
                   (shake:fault
                    :about "schema"
                    :detail (format nil "the client was built from ~a and this ~
                                         image is ~a; run make client"
                                    theirs ours)))
             (format t "~&; refused a client at schema ~a; this image is ~a~%"
                     theirs ours)
             nil))))

(defun %dispatch (server id text)
  (let* ((parsed (jzon:parse text))
         (type (frame:field-of parsed "type")))
    (cond ((null type)
           (format t "~&; a frame from ~a has no type~%" id))
          ((string= type "ready")
           (let ((client (client-of id server)))
             (when client (setf (client-drawing client) t))))
          ((string= type "ping")
           (let ((client (client-of id server)))
             (when client
               (send client (probe:pong :stamp (probe:ping-stamp parsed)
                                        :seq (probe:ping-seq parsed))))))
          ((string= type "hello")
           (if (%check-schema (client-of id server) (shake:hello-schema parsed))
               (let ((client (client-of id server)))
                 (when *on-join*
                   (fault:attempt (lambda () (funcall *on-join* id))
                                  "greeting a client"))
                 (when client (setf (client-greeted client) t)))
               (%close server id)))
          (t
           (let ((handle (d:at (handlers) type)))
             (if handle
                 (funcall handle id parsed)
                 (format t "~&; nothing handles a frame of type ~a~%" type)))))))

(defun %open (server socket id)
  (cond
    ((and *max-clients*
          (>= (length (d:keys (d:all (clients server)))) *max-clients*))
     (wsd:send socket (jzon:stringify
                       (shake:fault :about "full" :detail "at the player limit")))
     (wsd:close-connection socket)
     (format t "~&; ~a refused: full~%" id))
    (t
     (let ((client (make-client socket id)))
       (setf (client-seen client) (get-universal-time))
       (%writer client id)
       (d:keep! (clients server) id client)
       (send client (shake:welcome :id id :schema (frame:schema-hash))))
     (format t "~&; ~a connected~%" id))))

(defun sweep-idle (&optional (server *server*))
  (when (and server *idle-seconds*)
    (let ((now (get-universal-time)))
      (d:do-map (id client (d:all (clients server)))
        (when (> (- now (client-seen client)) *idle-seconds*)
          (format t "~&; ~a idle~%" id)
          (ignore-errors (wsd:close-connection (client-socket client)))
          (%close server id))))))

(defun %close (server id)
  (let ((client (client-of id server)))
    (when client (%shut client)))
  (d:drop! (clients server) id)
  (when *on-leave*
    (fault:attempt (lambda () (funcall *on-leave* id)) "letting a client go"))
  (format t "~&; ~a gone~%" id)
  (meter:report id)
  (meter:forget id)
  (echo:forget id))

(defun %no-delay (env)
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
         (%low-water raw))))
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

(defun handle-socket (env server)
  (%no-delay env)
  (let ((socket (wsd:make-server env))
        (id (client-id)))
    (wsd:on :open socket (lambda () (%open server socket id)))
    (wsd:on :message socket
            (lambda (text)
              (let ((client (client-of id server)))
                (when client (setf (client-seen client) (get-universal-time))))
              (fault:attempt (lambda () (%dispatch server id text))
                             "handling an inbound frame")))
    (wsd:on :close socket (lambda (&key code reason)
                            (declare (ignore code reason))
                            (%close server id)))
    (lambda (responder)
      (declare (ignore responder))
      (wsd:start-connection socket))))

(defun app (server)
  "Every request, in the order they are tried.

*EXTRA-ROUTES* comes first and not last, because a route may want a websocket:
the relay's /slynk is a websocket, and a game socket handler that ran first
would answer it before anything else got a look.

The game socket answers / and no other path. Answering every websocket meant
that with the relay switched off, the client's own slynk connection reached the
game handler instead, was sent a welcome frame, and tried to READ-FROM-STRING a
piece of JSON."
  (lambda (env)
    (let* ((path (getf env :path-info))
           (claimed (loop :for answering :in (routes)
                          :for answer := (funcall answering env path)
                          :when answer :return answer)))
      (cond (claimed)
            ((and (wsd:websocket-p env) (string= path "/"))
             (handle-socket env server))
            ((string= path "/")
             (list 200 '(:content-type "text/html; charset=utf-8"
                         :cache-control "no-cache")
                   (list (page:render))))
            ((string= path "/client.js") (serve-bundle "client.js" "application/javascript"))
            ((string= path "/jscl.js") (serve-bundle "jscl.js" "application/javascript"))
            ((string= path "/favicon.ico") (list 404 '() '("")))
            (t (list 404 '(:content-type "text/plain") (list "not here")))))))

(defun start (&key (port *port*) (address "127.0.0.1") (check-client t))
  "Serve the page and the socket.

ADDRESS is where to listen, and loopback is what it has always been: clack's own
default, so a game that never said is reachable from this machine and nowhere
else. \"0.0.0.0\" is every interface, for pointing a phone on the LAN at a
checkout. NIL is not a value: hunchentoot takes it and the socket never answers.

CHECK-CLIENT refuses to start against a bundle older than its sources, because
that failure is silent on both sides and looks exactly like a broken renderer.
It is the one thing worth being unable to start over.

Refuses a port that is already answering, for the reason %REFUSE-A-TAKEN-PORT
gives: the alternative is a second image printing the first one's URL.

Answers only once the port is accepting, so that whatever the caller does next
is dealing with a server that exists."
  (when check-client (build:assert-current))
  (port:refuse-a-taken-port port)
  (setf hunchentoot:*catch-errors-p* t)
  (let ((srv (make-instance 'server)))
    (setf (handler srv) (clack:clackup (app srv)
                                       :server :hunchentoot
                                       :port port
                                       :address address
                                       :use-thread t
                                       :debug nil
                                       :use-default-middlewares nil)
          *server* srv)
    (port:await port)
    (format t "~&; lge2 on http://localhost:~a  schema ~a~%"
            port (frame:schema-hash))
    srv))

(defun stop ()
  (when *server*
    (d:do-map (id client (d:all (clients *server*)))
      (declare (ignore id))
      (%shut client))
    (d:clear! (clients *server*))
    (echo:clear)
    (when (handler *server*) (clack:stop (handler *server*)))
    (setf *server* nil)
    (format t "~&; lge2 stopped~%"))
  t)
