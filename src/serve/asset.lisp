(defpackage #:lge2/serve/asset
  (:use #:cl)
  (:local-nicknames (#:d #:lge2/data)
                    (#:bulk #:lge2/gl/bulk)
                    (#:registry #:lge2/gl/registry)
                    (#:sock #:lge2/serve/socket))
  (:documentation "Generated octets, named, and reachable over HTTP.

WHAT THIS IS FOR IS THE ONE TRANSPORT A BROWSER CACHE CANNOT HELP WITH. Every
declaration in this engine goes down one websocket as JSON with base64 blobs,
and src/serve/meter.lisp counted what that costs a connection to examples/stage:
932,647 of 1,043,771 bytes were one tileset, in two frames, and every connect
and every reconnect paid for it again. The same octets behind a URL are a
request the browser answers out of its own cache the second time.

THE URL IS CONTENT-ADDRESSED: /asset/<name>/<hash>, the hash over the octets. It
is what makes an immutable Cache-Control honest rather than a promise the server
would have to keep by hand -- the bytes at a URL cannot change, because changing
them changes the URL. It is also what makes a browser reuse them across reloads,
across reconnects and in a second tab, none of which a websocket frame can do.
NOT SRC/SERVE/PAGE'S ASSET-URL, which busts on FILE-WRITE-DATE: for octets that
were generated there is no file, PROBE-FILE fails, and it hands back the path
unchanged and says nothing. That is the wrong hook and using it would be a bug
that never announces itself.

LIVE REDECLARATION IS THE POINT AND NOT AN EDGE CASE. This engine's whole
authoring loop is redefining a texture at a REPL and watching the wall in front
of you change colour, so re-registering under one name mints a NEW hash and a
new URL and announces it -- and LEAVES THE OLD BODY FETCHABLE. A client that was
part way through fetching the old URL when the form was re-evaluated must not be
handed a 404 for its trouble; what it finishes with is a picture one revision
old, which the frame it is already being sent will replace. The bodies go when
FORGET says so and not before.

ONE TABLE OF NAMES AND ONE OF BODIES, and the body table is keyed by the whole
URL rather than by the hash. Two assets under different names holding identical
octets hash the same, and a single hash key would have one name's FORGET take
the other's body away with it.

THERE ARE TWO SWITCHES AND THEY ARE THROWN AT DIFFERENT MOMENTS, ON PURPOSE.
Loading this file installs it as LGE2/GL/BULK's *SHIP* and *DROP*, so a large
declaration registers an asset whether or not anything is listening on a port;
that has to happen at load, because a game's SETUP declares its pictures before
its socket exists and a threshold that started applying half way through setup
would ship some of them and not others. SERVE is the other half and is a call:
it takes the route on the socket the game is already serving, and
LGE2/GAME/SERVE makes it for every game there is. As SYMBOLS and not #'FUNCTION
objects, so that redefining either at a REPL is in effect on the next
declaration rather than on the next image.")
  (:export #:asset #:defasset #:url-of #:octets-of #:forget #:serve #:unserve
           #:named #:assets #:route #:hash-of #:+route+
           #:name #:hash #:octets #:content-type #:url))
(in-package #:lge2/serve/asset)

(defvar *assets* (d:table)
  "Asset name to the ASSET now registered under it.")

(defvar *bodies* (d:table)
  "URL to the ASSET that answers it, including the ones a redeclaration
replaced. This is what the route reads and it is the reason an old URL goes on
working.")

(defparameter +prefix+ "/asset/")

(defparameter +route+ :asset
  "The name SERVE installs the route under. Named, so a second SERVE replaces
rather than doubles and UNSERVE has something to take back.")

(defclass asset ()
  ((name :initarg :name :reader name)
   (hash :initarg :hash :reader hash)
   (octets :initarg :octets :reader octets)
   (content-type :initarg :content-type :reader content-type)
   (url :initarg :url :reader url))
  (:documentation "One body: the octets, what to call them, and the one URL they
will ever be at. Every slot is derived at registration and none of them moves
afterwards, which is what CONTENT-ADDRESSED means here."))

(defmethod print-object ((a asset) stream)
  (print-unreadable-object (a stream :type t)
    (format stream "~a ~:d octets ~a" (name a) (length (octets a)) (hash a))))

(defun hash-of (octets)
  "OCTETS as sixteen hex digits, for putting in a URL.

TWO THIRTY-TWO BIT LANES IN ONE PASS AND NOT ONE SIXTY-FOUR BIT HASH. A fixnum
on this implementation is sixty-two bits, so a 64-bit FNV multiplies into a
bignum on every one of seven hundred thousand octets and allocates all the way
down a tileset. FNV-1a and djb2 side by side stay inside a fixnum -- the widest
intermediate is a 32-bit accumulator times 16777619, which is under 2^56 -- and
answer sixty-four bits between them for one walk of the bytes.

Not a cryptographic hash and it does not have to be. What it stands against is
two assets in one image colliding by accident, and it is not asked to stand
against anyone choosing octets on purpose: nothing here serves what it was not
handed by the image itself."
  (declare (type (simple-array (unsigned-byte 8) (*)) octets)
           (optimize (speed 3) (safety 1)))
  (let ((a 2166136261)
        (b 5381))
    (declare (type (unsigned-byte 32) a b))
    (dotimes (i (length octets))
      (let ((x (aref octets i)))
        (setf a (ldb (byte 32 0) (* (logxor a x) 16777619))
              b (ldb (byte 32 0) (+ (* b 33) x)))))
    (format nil "~(~8,'0x~8,'0x~)" a b)))

(defun named (name)
  (d:at (d:all *assets*) name))

(defun assets ()
  (sort (d:vals (d:all *assets*)) #'string< :key #'name))

(defun url-of (name)
  "The URL the asset called NAME is at now, or NIL."
  (let ((found (named name)))
    (and found (url found))))

(defun octets-of (name)
  (let ((found (named name)))
    (and found (octets found))))

(defun %checked (name octets type)
  "OCTETS as a specialised octet vector, or an error saying what arrived.

Every check is before the KEEP!, which is the rule every registry here follows:
what a caller gets for handing in a general vector of numbers is an error where
it was said, rather than a 200 with an empty body an hour later. Clack writes
only a specialised vector and drops anything else into a log."
  (unless (and (stringp name) (plusp (length name)))
    (error "an asset is registered under ~s; a name is a string with ~
            something in it" name))
  (unless (stringp type)
    (error "asset ~a declares content type ~s; that is a string" name type))
  (unless (typep octets '(vector (unsigned-byte 8)))
    (error "asset ~a is ~s; an asset is a vector of octets" name
           (type-of octets)))
  (if (typep octets '(simple-array (unsigned-byte 8) (*)))
      octets
      (coerce octets '(simple-array (unsigned-byte 8) (*)))))

(defun asset (name octets &key (type "application/octet-stream"))
  "Register OCTETS under NAME and answer the URL they are now at.

Redeclaring replaces what NAME means and mints a new URL, because the hash is
over the octets; the URL it replaces goes on answering until FORGET. The
notification follows the KEEP!, so an asset that fails a check notifies nothing
and what was registered before it is what is still registered."
  (let* ((body (%checked name octets type))
         (hash (hash-of body))
         (found (make-instance 'asset
                               :name name :hash hash :octets body
                               :content-type type
                               :url (format nil "~a~a/~a" +prefix+ name hash))))
    (d:keep! *bodies* (url found) found)
    (d:keep! *assets* name found)
    (registry:changed :asset name)
    (url found)))

(defmacro defasset (name octets &body options)
  `(asset ,name ,octets ,@options))

(defun forget (name)
  "Drop the asset called NAME and every body ever registered under it.

The bodies go here and only here. Keeping them is what a mid-fetch client is
owed across a redeclaration; keeping them forever is a leak of exactly the size
of the thing an author is iterating on.

Silent about a name nobody registered, so unwinding is unconditional and a
FORGET of a small declaration that never shipped an asset says nothing to the
registry -- there was no change to announce."
  (let ((had (named name)))
    (when had
      (d:drop! *assets* name)
      (d:do-map (at body (d:all *bodies*))
        (when (string= name (name body)) (d:drop! *bodies* at)))
      (registry:changed :asset name)
      name)))

(defun route (env path)
  "SOCK:*EXTRA-ROUTES* entry. Declines anything that is not under /asset/.

A PATH THAT IS NOT AN ASSET IS DECLINED AND AN ASSET THAT IS NOT HERE IS A 404,
and the difference matters: declining lets the page, the bundle and the game
socket go on being answered by the routes after this one, while a 404 is this
route saying it owns the path and there is nothing at it. What produces the
second is a URL whose octets have been forgotten, which is exactly what a very
old bookmark of a live-edited texture is."
  (declare (ignore env))
  (when (and (>= (length path) (length +prefix+))
             (string= +prefix+ path :end2 (length +prefix+)))
    (let ((found (d:at (d:all *bodies*) path)))
      (if found
          (sock:serve-bytes (octets found) (content-type found)
                            :cache-control "public, max-age=31536000, immutable")
          (list 404 '(:content-type "text/plain") (list "no such asset"))))))

(defun serve ()
  "Answer /asset/ on the socket the game is already serving, and answer the
route's name. Nothing to restart and nothing to configure, the way the relay's
own route is taken."
  (sock:route +route+ #'route))

(defun unserve ()
  (sock:unroute +route+))

(setf bulk:*ship* 'asset
      bulk:*drop* 'forget)
