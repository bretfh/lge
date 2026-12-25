(defpackage #:lisp-graphics/gl/bulk
  (:use #:cl)
  (:documentation "How big is too big to put down the socket, in one place.

THERE IS ONE NUMBER AND IT IS *LIMIT*. A mesh and a texture are the only two
declarations that carry bulk, they are declared in two files, and a threshold
written down in both is a threshold that gets changed in one of them. So the
number lives here, the decision is SHIP, and gl/mesh.lisp and gl/texture.lisp
ask rather than answer.

WHAT MADE THE NUMBER IS A MEASUREMENT AND NOT A GUESS. src/serve/meter.lisp
counted a connection to examples/stage:

    1,043,771 bytes in 472 frames over 4.7s
      texture      932,647 in 2
      pose          37,816 in 116
      draws         33,640 in 232

One tileset is eighty-nine per cent of a connection, in two frames, and a
websocket is the one transport a browser cache cannot help with: every connect
and every reconnect pays it again. The same octets behind a content-addressed
URL are fetched once and reused across reloads, reconnects and a second tab.

*SHIP* IS A HOOK AND NOT A CALL, AND THAT IS THE LOAD ORDER TALKING. src/gl is
declaration and knows nothing about ports: the same files are read by tests, by
tools and by a build that never opens one, and lisp-graphics/serve/asset is loaded long
after this. So this file states the question and whatever can answer it installs
itself. With nothing installed every declaration rides the socket exactly as it
did, which is what makes HTTP an addition rather than a rewrite.

A KIND AND A NAME AND NOT JUST A NAME. Two registries hand names in here and
nothing stops a game calling its floor mesh and its floor texture the same
thing; the kind in front of the name is what keeps one from taking the other's
octets away when it is forgotten.")
  (:export #:*limit* #:*ship* #:*drop* #:largep #:ship #:unship #:shipped
           #:asset-name #:joined #:defer #:resolve #:local-table))
(in-package #:lisp-graphics/gl/bulk)

(defparameter *limit* 65536
  "Octets above which a declaration's bulk goes over HTTP instead of the socket.

SIXTY-FOUR KILOBYTES, and the argument for it is the meter's output above. Below
this a whole declaration is under ninety kilobytes once base64 has taken its
third, which is a frame among frames and not a connection; above it, a second
request the browser caches forever is cheaper than the same octets on every
connect. examples/stage's tileset is 699,050 octets and goes over; its palette
placeholder is 48 and does not, and neither does any mesh or texture declared
anywhere in this tree's tests, which is deliberate: a threshold that moved what
the suite measures would be a threshold the suite could not measure.

A PARAMETER AND NOT A CONSTANT. A game with one enormous mesh and a local
browser may want it higher, and a game on a slow link lower, and the number is
the sort of thing that is argued about with a meter rather than settled here.")

(defvar *ship* nil
  "Called with an asset name, one octet vector and a :TYPE, answering the URL to
send in place of those octets. NIL until something installs one, and NIL is the
socket.

THE TYPE IS PASSED BECAUSE THE BROWSER IS NOT THE ONLY READER. A mip chain is
octets to everything and its content type is a formality; a sound is a thing a
person may open in another tab, and a WAV served as application/octet-stream
downloads instead of playing. It costs one keyword to be right.")

(defvar *drop* nil
  "Called with an asset name when the declaration that owned those octets is
forgotten. The other half of *SHIP*: retire its current declaration immediately,
with a bounded download grace period for URLs already delivered to clients.")

(defun largep (n)
  "Whether N octets is more than this engine will put in one frame."
  (> n *limit*))

(defun asset-name (kind name)
  "The name KIND's declaration called NAME is registered under, as one string."
  (concatenate 'string (string-downcase (symbol-name kind)) "/" name))

(defun joined (parts total)
  "PARTS, one octet vector after another, in one fresh vector of TOTAL octets."
  (let ((out (make-array total :element-type '(unsigned-byte 8)))
        (at 0))
    (dolist (part parts out)
      (replace out part :start1 at)
      (incf at (length part)))))

(defun ship (kind name parts &key type always)
  "PARTS as one asset, if there are enough octets in them to be worth it, and
the URL it answers. NIL means the caller puts them on the wire itself.

MEASURED BEFORE IT IS JOINED. A small declaration is the common case and the
concatenation is the only allocation on this path, so the sum is taken over the
parts and the copy is made only once the answer is already yes.

ALWAYS IS FOR A DECLARATION WITH NOWHERE ELSE TO PUT ITS BYTES. The limit
answers whether a frame or a second request is cheaper, and that is a real
question for a mesh or a picture, both of which have a field to ride in. A
sound has none: LISP-GRAPHICS/WIRE/SOUND carries clip URLs and there is no arm of it
that could carry octets, so a small clip is not a cheap frame, it is a clip
that does not arrive. Such a caller says so here rather than lowering a
threshold everything else reads."
  (let ((total (reduce #'+ parts :key #'length)))
    (when (and *ship* (or always (largep total)))
      (funcall *ship* (asset-name kind name) (joined parts total)
               :type (or type "application/octet-stream")))))

(defun unship (kind name)
  "Let go of whatever KIND's NAME was shipping. No error when it shipped
nothing, so a FORGET is unconditional."
  (when *drop*
    (funcall *drop* (asset-name kind name))))

(defun shipped (kind name parts encode)
  "Two values: the URL PARTS went to, or NIL, and one entry per part.

THE ENTRY IS THE BYTES OR THE COUNT OF THEM AND THE URL SAYS WHICH. A frame
carrying several blobs -- a texture's mip chain is the case -- has to say where
one ends and the next begins once they are all one body, and the field that
carried the blobs is the field that already has one slot per blob. So it goes on
having one slot per blob: ENCODE of the octets while they ride the socket, and
their length once they ride HTTP. Nothing has to be derived on the client and no
second field exists to disagree with the first."
  (let ((url (ship kind name parts)))
    (values url
            (coerce (if url (mapcar #'length parts) (mapcar encode parts))
                    'vector))))

(defstruct (publication (:constructor make-publication (encode)))
  encode (publisher :unpublished) value (lock (lisp-graphics/implementation:make-mutex :name "media publication")))

(defun resolve (publication)
  "Materialize a publication against the active transport, once per publisher."
  (lisp-graphics/implementation:with-mutex ((publication-lock publication))
    (unless (eq *ship* (publication-publisher publication))
      (setf (publication-value publication) (funcall (publication-encode publication))
            (publication-publisher publication) *ship*))
    (publication-value publication)))

(defmacro defer (&body body)
  "Keep canonical data local. Preserve eager publication for legacy browser declarations."
  `(let ((publication (make-publication (lambda () ,@body))))
     (when *ship* (resolve publication))
     publication))

(defun local-table (name)
  "Start with the declarations made at load time. Each session updates its own persistent map."
  (lisp-graphics/app/runtime:register-local
   name (lambda (backend symbol)
          (declare (ignore backend))
          (lisp-graphics/data:box (lisp-graphics/data:all (symbol-value symbol))))))

(dolist (name '(*ship* *drop*))
  (lisp-graphics/app/runtime:register-local
   name (lambda (backend symbol) (and (eq backend :browser) (lisp-graphics/implementation:global-value symbol)))))
(lisp-graphics/app/runtime:register-local
 'lisp-graphics/gl/registry::*listeners*
 (lambda (backend symbol)
   (declare (ignore backend symbol))
   (let ((listeners (lisp-graphics/data:table)))
     (lisp-graphics/data:keep! listeners "application-recording"
       (lambda (kind name)
         (unless (eq kind :asset)
           (lisp-graphics/app/runtime:resource-changed kind name))))
     listeners)))
