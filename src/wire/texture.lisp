(defpackage #:lisp-graphics/wire/texture
  (:use #:cl #:lisp-graphics/wire/frame)
  (:documentation "One picture, and the word that takes it away.

LEVELS ARE A VECTOR OF BASE64 STRINGS AND NOT ONE BLOB. Coarsest last, and one
string per level, because a level is what texImage takes: the client hands each
string to atob and uploads the array it gets, and a single concatenated blob
would have the client computing offsets into it out of dimensions it would then
have to trust. Every one of them is a u8-blob's string by another name, which is
the case lisp-graphics/wire/blob's fast path exists for -- texture octets are already
octets, and rounding half a megabyte of them through a scratch buffer to arrive
at what they already were is the whole cost of sending a picture.

SIZE MATTERS HERE MORE THAN ANYWHERE ELSE ON THIS WIRE. horror-lge's atlas is 26
layers of 64 pixels square with a full mip chain: 568 KB of octets, 757 KB once
base64 has taken its third, and it goes as ONE FRAME. The socket has no chunking
and no backpressure, so that frame is a single send that occupies the handler
thread for as long as it takes and a single message the browser holds entire
before any of it is parsed. It works at that size. It is not a mechanism that
grows: a 2048 pixel atlas is a thousand times the pixels, and the answer when
one is wanted is not a bigger frame through this wire.

SO THERE IS A URL, AND WHEN IT IS FILLED IN THE LEVELS ARE COUNTS RATHER THAN
BYTES. Over LISP-GRAPHICS/GL/BULK:*LIMIT* octets the whole chain is registered as one
asset and fetched over HTTP, which is the one thing that makes a browser cache
useful: a websocket message is paid for again on every connect and every
reconnect, and a content-addressed URL is fetched once and reused across
reloads, reconnects and a second tab. LEVELS goes on being one entry per level,
coarsest last, in both cases -- the base64 of that level while the chain rides
the socket, and that level's octet count once it rides HTTP -- so the client
splits one body with the loop it already uploads a chain with, and nothing about
where a level begins has to be worked out from dimensions and a texel format
written down twice. A frame with neither is a complaint and not a crash.

THE FORMAT TRAVELS AS THREE ENUM NAMES. Internal format, pixel format and pixel
type are GL's own table -- RGBA8 is fed by RGBA and UNSIGNED_BYTE and by nothing
else -- and sending all three keeps that table on the side that wrote the octets
rather than making the client reconstruct it. They are not called FORMAT and TYPE
because a field name becomes a variable in the generated constructor, and binding
CL's own symbols is a package lock violation rather than a style question.

KIND, THE FILTERS AND THE WRAPS ARE ENUM NAMES TOO, never numbers: the client
resolves each through the one table it declares them in, so a name nobody listed
is an error where it is said rather than an undefined read reaching texParameteri
and configuring a sampler out of NaN.")
  (:export #:texture #:texture-name #:texture-kind #:texture-width
           #:texture-height #:texture-layers #:texture-levels
           #:texture-internal #:texture-channels #:texture-element
           #:texture-min-filter #:texture-mag-filter
           #:texture-wrap-s #:texture-wrap-t #:texture-url
           #:untexture #:untexture-name #:texture-key))
(in-package #:lisp-graphics/wire/texture)

(defun texture-key (name)
  "The one slot a client holds the picture called NAME in.

TEXTURE AND UNTEXTURE SHARE IT, for the reason LISP-GRAPHICS/WIRE/MESH:MESH-KEY gives.
This is the key an author's afternoon pays for: a DEFTEXTURE is re-evaluated
every time the buffer it sits in is saved, and most of those evaluations produce
the bytes that were already there. Unchanged, the second one is a string
comparison and no frame at all. Five saves of examples/stage's tileset is one
frame of 362 bytes where it was five of 1,810; the frame is small because its
levels went over HTTP, and a declaration under LISP-GRAPHICS/GL/BULK:*LIMIT* that stays
inline saves proportionally more."
  (concatenate 'string "texture/" name))

(defframe texture ()
  (name :string)
  (kind :string)
  (width :int)
  (height :int)
  (layers :int)
  (levels :raw)
  (internal :string)
  (channels :string)
  (element :string)
  (min-filter :string)
  (mag-filter :string)
  (wrap-s :string)
  (wrap-t :string)
  (url :string))

(defframe untexture ()
  (name :string))
