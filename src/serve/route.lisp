(defpackage #:lisp-graphics/serve/route
  (:use #:cl)
  (:local-nicknames (#:d #:lisp-graphics/data)
                    (#:page #:lisp-graphics/serve/page))
  (:documentation "What answers a request that is not the game's own socket.

ITS OWN FILE BECAUSE IT IS ITS OWN IDEA. src/serve/socket.lisp is the socket,
the clients on it and what arrives down it; this is the HTTP side, which the
socket happens to ride on and which three other things in this tree use without
caring that there is a socket at all -- the asset path serves octets, the relay
answers a second websocket, and a game may answer anything it likes. Keeping
them together made one file two files' worth of subject, which the line limit
noticed before a reader did.

A ROUTE IS TRIED BEFORE ANYTHING ELSE, so that a route may claim a websocket:
the relay's /slynk is one, and a game socket handler that ran first would answer
it before anything else got a look.")
  (:export #:*extra-routes* #:route #:unroute #:routes
           #:serve-bundle #:serve-bytes))
(in-package #:lisp-graphics/serve/route)

(defvar *extra-routes* (d:table)
  "Routes tried before anything else, by name.

A TABLE AND NOT A LIST OF FUNCTIONS. It was a list, added to with PUSHNEW on
#'ROUTE and removed with REMOVE, which works only because SBCL answers an EQ
object for a global DEFUN -- so redefining an installed route at a REPL left the
old one in the list, still answering, with the new one never reached. Named, a
second registration replaces.")

(defun route (name function)
  "Have FUNCTION answer requests, under NAME. It is called with the request
environment and the path, and answers NIL to decline."
  (d:keep! *extra-routes* name function)
  name)

(defun unroute (name)
  (d:drop! *extra-routes* name)
  nil)

(defun routes ()
  (d:vals (d:all *extra-routes*)))
(defun serve-bundle (name type)
  "The static file NAME, from memory, under a URL that names its content.

IMMUTABLE, BECAUSE THE URL CHANGES WHEN THE BYTES DO. See LISP-GRAPHICS/SERVE/PAGE:BUNDLE.
Served as octets and not as a pathname, so nothing downstream answers a
conditional request out of the file's date, which in a store is 1970 forever."
  (let ((held (page:bundle name)))
    (if held
        (serve-bytes (cdr held) type
                     :cache-control "public, max-age=31536000, immutable")
        (list 404 '(:content-type "text/plain") (list "not here")))))

(defun serve-bytes (octets type &key (cache-control "no-cache"))
  "OCTETS as the whole of a 200, under content type TYPE.

CLACK TAKES AN OCTET VECTOR AS A BODY, AND IT HAS TO BE A SPECIALISED ONE. This
was looked up rather than guessed: clack.handler.hunchentoot's HANDLE-RESPONSE
dispatches the body with an ETYPECASE over NULL, PATHNAME, LIST and
(VECTOR (UNSIGNED-BYTE 8)), and the last arm writes the vector straight to the
socket. Nothing else is a body. A general vector holding numbers -- which is
what COERCE to VECTOR or a MAKE-ARRAY without an element type gives you --
misses every arm, and the ETYPECASE error is caught by the handler's own
HANDLER-CASE and PRINCed to *ERROR-OUTPUT*, so the caller sees a 200 with an
empty body and a line in a log nobody was reading. Hence the coercion here,
where it can be done once and be right.

THE LENGTH IS SENT BECAUSE THE HANDLER WILL NOT SEND IT. Its own source says as
much, in a commented-out SETF of CONTENT-LENGTH* and a note about not being
convinced; without one hunchentoot chunks the response, which works and costs a
browser the progress bar and this engine the one number a meter would want."
  (let ((body (if (typep octets '(simple-array (unsigned-byte 8) (*)))
                  octets
                  (coerce octets '(simple-array (unsigned-byte 8) (*))))))
    (list 200 (list :content-type type
                    :content-length (length body)
                    :cache-control cache-control)
          body)))
