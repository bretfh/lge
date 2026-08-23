(defpackage #:lge2/serve/socket
  (:use #:cl)
  (:local-nicknames (#:d #:lge2/data)
                    (#:fault #:lge2/run/fault)
                    (#:frame #:lge2/wire/frame)
                    (#:shake #:lge2/wire/handshake)
                    (#:page #:lge2/serve/page)
                    (#:build #:lge2/build/client)
                    (#:jzon #:com.inuoe.jzon)
                    (#:wsd #:websocket-driver))
  (:documentation "The socket, the client registry, and inbound dispatch.

Dispatch is a registry and not a COND. ON names a frame type and what to do with
it, so a game adds a verb without editing the engine, and asking what the server
understands is reading a table rather than reading a branch.")
  (:export #:start #:stop #:on #:forget #:handlers #:*server*
           #:server #:clients #:send #:broadcast #:client-id #:*port*
           #:*extra-routes*))
(in-package #:lge2/serve/socket)

(defvar *server* nil)
(defvar *port* 8080)
(defvar *handlers* (d:table))
(defvar *extra-routes* '())

(defclass server ()
  ((handler :initform nil :accessor handler)
   (clients :initform (d:table) :reader clients))
  (:documentation "One running engine. CLIENTS is session id to socket; being a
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

(defun client-id ()
  (format nil "~36,8,'0r" (random (expt 36 8))))

(defun send (socket table)
  (wsd:send socket (jzon:stringify table)))

(defun broadcast (table &optional (server *server*))
  "One frame to everyone. Stringified once: the JSON is the same for every
socket, and building it per client is the commonest way a broadcast becomes the
expensive part of a tick."
  (when server
    (let ((text (jzon:stringify table)))
      (d:do-map (id socket (d:all (clients server)))
        (declare (ignore id))
        (fault:attempt (lambda () (wsd:send socket text)) "sending a frame")))))

(defun %check-schema (socket theirs)
  (let ((ours (frame:schema-hash)))
    (cond ((eql theirs ours) t)
          (t (send socket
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
          ((string= type "hello")
           (unless (%check-schema (d:at (d:all (clients server)) id)
                                  (shake:hello-schema parsed))
             (d:drop! (clients server) id)))
          (t
           (let ((handle (d:at (handlers) type)))
             (if handle
                 (funcall handle id parsed)
                 (format t "~&; nothing handles a frame of type ~a~%" type)))))))

(defun %open (server socket id)
  (d:keep! (clients server) id socket)
  (send socket (shake:welcome :id id :schema (frame:schema-hash)))
  (format t "~&; ~a connected~%" id))

(defun %close (server id)
  (d:drop! (clients server) id)
  (format t "~&; ~a gone~%" id))

(defun handle-socket (env server)
  (let ((socket (wsd:make-server env))
        (id (client-id)))
    (wsd:on :open socket (lambda () (%open server socket id)))
    (wsd:on :message socket
            (lambda (text)
              (fault:attempt (lambda () (%dispatch server id text))
                             "handling an inbound frame")))
    (wsd:on :close socket (lambda (&key code reason)
                            (declare (ignore code reason))
                            (%close server id)))
    (lambda (responder)
      (declare (ignore responder))
      (wsd:start-connection socket))))

(defun serve-file (name type)
  (let ((path (page:static-path name)))
    (if (probe-file path)
        (list 200 (list :content-type type :cache-control "no-cache") path)
        (list 404 '(:content-type "text/plain") (list "not here")))))

(defun app (server)
  (lambda (env)
    (let ((path (getf env :path-info)))
      (cond ((wsd:websocket-p env) (handle-socket env server))
            ((string= path "/")
             (list 200 '(:content-type "text/html; charset=utf-8")
                   (list (page:render))))
            ((string= path "/client.js") (serve-file "client.js" "application/javascript"))
            ((string= path "/jscl.js") (serve-file "jscl.js" "application/javascript"))
            ((string= path "/favicon.ico") (list 404 '() '("")))
            (t (or (loop :for route :in *extra-routes*
                         :for answer := (funcall route env path)
                         :when answer :return answer)
                   (list 404 '(:content-type "text/plain") (list "not here"))))))))

(defun start (&key (port *port*) (check-client t))
  "Serve the page and the socket.

CHECK-CLIENT refuses to start against a bundle older than its sources, because
that failure is silent on both sides and looks exactly like a broken renderer.
It is the one thing worth being unable to start over."
  (when check-client (build:assert-current))
  (setf hunchentoot:*catch-errors-p* t)
  (let ((srv (make-instance 'server)))
    (setf (handler srv) (clack:clackup (app srv)
                                       :server :hunchentoot
                                       :port port
                                       :use-thread t
                                       :debug nil
                                       :use-default-middlewares nil)
          *server* srv)
    (format t "~&; lge2 on http://localhost:~a  schema ~a~%"
            port (frame:schema-hash))
    srv))

(defun stop ()
  (when *server*
    (when (handler *server*) (clack:stop (handler *server*)))
    (setf *server* nil)
    (format t "~&; lge2 stopped~%"))
  t)
