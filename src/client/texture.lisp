(defpackage #:lisp-graphics/client/texture
  (:use #:cl #:jscl/ffi)
  (:import-from #:lisp-graphics/client/js #:aget #:alen #:complain)
  (:import-from #:lisp-graphics/client/asset #:fetch-bytes #:cancel-fetch)
  (:import-from #:lisp-graphics/client/gl #:context #:constant #:constant-named #:set-1i)
  (:import-from #:lisp-graphics/wire/frame #:decode #:absent-p)
  (:import-from #:lisp-graphics/wire/texture #:texture-name #:texture-kind #:texture-width
                #:texture-height #:texture-layers #:texture-levels
                #:texture-internal #:texture-channels #:texture-element
                #:texture-min-filter #:texture-mag-filter #:texture-wrap-s
                #:texture-wrap-t #:texture-url)
  (:documentation "Textures on the card, held by name, and nothing that knows
what a texture is of.

The registry is an alist rebuilt on write, the way *PROGRAMS* is in gl.lisp and
*MESHES* is in mesh.lisp, and a handle is a plain JS object. There is no DEFCLASS
and no DEFSTRUCT anywhere in this client and no evidence that JSCL's accessors
work; nothing here is going to be the first to find out.

NOTHING IN THIS FILE CALLS generateMipmap AND NOTHING SHOULD. Every level arrives
from the server, because box-filtering a cut surface's alpha averages its holes
away: a railing turns solid at distance and splits back into bars as you walk up
to it, with nothing anywhere reporting a fault, and generateMipmap is that box
filter with no way to say otherwise. The server rescales each level to hold its
coverage and sends the chain.

BYTES COME OUT OF THE FFI AND NEVER OUT OF MAKE-ARRAY. Each level is a base64
string decoded to a Uint8Array by the wire's own decoder, which is native
JavaScript for a reason: half a megabyte through a cross-compiled per-byte loop
is most of a second, and the same loop as JS is tens of milliseconds.

A PICTURE ARRIVES ONE OF TWO WAYS AND LEVELS IS ONE ENTRY PER LEVEL IN BOTH. A
small one carries the base64 of each level and goes up here and now; a large one
carries a URL and a level's OCTET COUNT where its base64 was, and goes up when
the fetch lands. Splitting one body by counts the frame carried is what keeps
this file from having to know how many bytes a texel is -- the server knows,
because the server wrote them. A frame with neither is a complaint that names
the texture, because a texture that quietly never uploaded is a black surface
and a black surface says nothing about its cause.

A NAME OWNS ITS TEXTURE AND FREES IT WHEN IT IS REPLACED. horror-lge deleted no
GL object of any kind, and its own note about the leak only ever counts the
meshes -- deleteTexture appears nowhere in it at all. An atlas is half a megabyte
on the card and a retexture is a resend, so the same omission here would leak a
texture per edit of the workflow this engine exists for.")
  (:export #:add-texture #:drop-texture #:bind-texture #:texture-named
           #:hold-texture #:*on-texture*))
(in-package #:lisp-graphics/client/texture)

(defvar *textures* '())
(defvar *revision* 0 "Changes when a registry handle is installed or removed.")
(defvar *on-texture* '())
(defvar *texture-at* (new #j:Object)
  "A PROPERTY LOOKUP AND NOT A LIST WALK, like *LOCATIONS* below and for the same
measurement: read once per pass per frame, and ASSOC with STRING= walks the
alist and then the name a character at a time.")

(defun texture-named (name)
  (let ((found (oget *texture-at* name)))
    (if (eq found #j:undefined) nil found)))

(defun drop-texture (name)
  (cancel-fetch (concatenate 'string "texture/" name))
  (%delete-texture name))

(defun %delete-texture (name)
  "Delete the texture called NAME. Actually delete it: this is the call
horror-lge never made anywhere."
  (let ((held (texture-named name)))
    (when held
      (incf *revision*)
      ((oget (context) "deleteTexture") (oget held "handle"))
      (setf *textures* (remove name *textures* :key #'car :test #'string=))
      ((oget #j:Reflect "deleteProperty") *texture-at* (jsstring name))
      name)))

(defun %levels (gl target arrayp internal channels element width height layers
                levels body)
  "Upload every level, halving the dimensions as it goes.

The level index is the mip level and the dimensions are the ones that level has,
not the base's. A texture whose levels disagree with their dimensions is
incomplete and samples black, which is why the server checks every one of them
before it sends any.

BODY IS THE FETCHED OCTETS OR NIL, AND THAT IS THE ONLY DIFFERENCE BETWEEN THE
TWO WAYS IN. With NIL, an entry of LEVELS is that level's base64 and is decoded;
with a Uint8Array, an entry is that level's octet count and the level is a view
into the body at the offset the counts before it add up to. A view and not a
copy: texImage reads a view exactly as it reads an array, and copying half a
megabyte to hand the same bytes to the same call is the cost this transport
exists to avoid.

texImage3D for an array and texImage2D for a plain one, and no unpack alignment
is set because RGBA8 rows are a multiple of four however wide they are.
For FLOAT uploads, make a float view over the exact mip byte range,
including the starting offset into a shared body."
  (let ((w width)
        (h height)
        (at 0))
    (dotimes (i (alen levels))
      (let ((bytes (if (eq body nil)
                       (decode :u8-blob (aget levels i))
                       (let ((n (aget levels i)))
                         (setf at (+ at n))
                         ((oget body "subarray") (- at n) at)))))
        (when (= element (constant :float))
          (setf bytes (new #j:Float32Array (oget bytes "buffer")
                           (oget bytes "byteOffset") (/ (oget bytes "byteLength") 4))))
        (if arrayp
            ((oget gl "texImage3D") target i internal w h layers 0
             channels element bytes)
            ((oget gl "texImage2D") target i internal w h 0
             channels element bytes)))
      (setf w (max 1 (floor w 2))
            h (max 1 (floor h 2))))))

(defun hold-texture (name held)
  "Put HELD under NAME, replacing whatever was there.

Exported because this file is not the only uploader. A palette is a float
texture built entirely on the client and never declared on the server, so
SRC/CLIENT/SKIN.LISP makes its own handle -- but BIND-TEXTURE looks here, so an
uploader keeping its own list would upload something no pass could ever bind.
The registry is one place and this is the way into it."
  (incf *revision*)
  (setf (oget *texture-at* name) held)
  (setf *textures* (cons (cons name held)
                         (remove name *textures* :key #'car :test #'string=)))
  name)

(defun %upload (frame body)
  "The card's half: one texture object, every level of it, and four parameters.

Takes the frame rather than a dozen arguments, so a socket handler is one line
and no caller has to keep thirteen positions in the right order.

The four sampler parameters are set every time and not defaulted. GL's own
default minification is NEAREST_MIPMAP_LINEAR, so a texture uploaded with one
level and no parameters set is incomplete and samples black -- and nothing about
that is reported. The server refuses that combination at declaration; setting
them here means the card is never asked to fall back on a default this engine
does not control.

THE DIMENSIONS ARE KEPT ALONGSIDE THE HANDLE BECAUSE NOTHING ELSE CAN ANSWER
THEM. WebGL2 is ES 3.0 and has no glGetTexLevelParameter, so once the levels are
uploaded the card will not say how big they are; a texture redeclared at a
smaller size and one that never arrived look identical from outside. Three
numbers a texture is nothing to hold and it is the only way anything -- a
harness, a tool, or a pass sizing itself to what it binds -- can tell the
difference."
  (if (%posed-p (texture-name frame))
      (texture-name frame)
      (%upload-now frame body)))

(defvar *anisotropy* nil)

(defun %anisotropic (gl target)
  (when (null *anisotropy*)
    (let ((ext ((oget gl "getExtension") (jsstring "EXT_texture_filter_anisotropic"))))
      (setf *anisotropy*
            (if (or (eq ext #j:null) (eq ext #j:undefined))
                :none
                (cons (oget ext "TEXTURE_MAX_ANISOTROPY_EXT")
                      (min 8 ((oget gl "getParameter") (oget ext "MAX_TEXTURE_MAX_ANISOTROPY_EXT"))))))))
  (unless (eq *anisotropy* :none)
    ((oget gl "texParameterf") target (car *anisotropy*) (cdr *anisotropy*))))

(defun %upload-now (frame body)
  (let* ((gl (context))
         (name (texture-name frame))
         (kind (texture-kind frame))
         (arrayp (string= kind "TEXTURE_2D_ARRAY"))
         (target (constant-named kind))
         (handle nil))
    (%delete-texture name)
    (setf handle ((oget gl "createTexture")))
    ((oget gl "bindTexture") target handle)
    (%levels gl target arrayp
             (constant-named (texture-internal frame))
             (constant-named (texture-channels frame))
             (constant-named (texture-element frame))
             (texture-width frame) (texture-height frame)
             (texture-layers frame) (texture-levels frame) body)
    ((oget gl "texParameteri") target (constant :texture-min-filter)
     (constant-named (texture-min-filter frame)))
    ((oget gl "texParameteri") target (constant :texture-mag-filter)
     (constant-named (texture-mag-filter frame)))
    ((oget gl "texParameteri") target (constant :texture-wrap-s)
     (constant-named (texture-wrap-s frame)))
    ((oget gl "texParameteri") target (constant :texture-wrap-t)
     (constant-named (texture-wrap-t frame)))
    (when (search "MIPMAP" (texture-min-filter frame))
      (%anisotropic gl target))
    (let ((held (new #j:Object)))
      (setf (oget held "handle") handle
            (oget held "target") target
            (oget held "width") (texture-width frame)
            (oget held "height") (texture-height frame)
            (oget held "layers") (texture-layers frame))
      (hold-texture name held))
    (when *on-texture*
      (let* ((levels (texture-levels frame))
             (first (if (eq body nil)
                        (decode :u8-blob (aget levels 0))
                        ((oget body "subarray") 0 (aget levels 0)))))
        (dolist (hook *on-texture*)
          (funcall hook name (texture-width frame) (texture-height frame) first))))
    name))

(defun add-texture (frame)
  "Upload the texture FRAME describes, however its octets arrived.

Inline levels go up here and now. A URL is fetched and goes up when it lands,
which is a few frames in which BIND-TEXTURE finds nothing under the name and the
pass that binds it says so once. A frame carrying neither is a complaint naming
the texture: uploading a guess would be a black surface, and a black surface says
nothing about its cause."
  (if (%posed-p (texture-name frame))
      (texture-name frame)
      (%add-texture frame)))

(defun %posed-p (name)
  (let ((held (texture-named name)))
    (and held (not (absent-p (oget held "joints"))))))

(defun %add-texture (frame)
  (let ((url (texture-url frame))
        (levels (texture-levels frame)))
    (cond ((not (absent-p url))
           (fetch-bytes url (lambda (body)
                              (unless (%posed-p (texture-name frame))
                                (%upload frame body)))
                        (concatenate 'string "texture/" (texture-name frame))))
          ((absent-p levels)
           (complain (concatenate 'string "texture " (texture-name frame)
                                  " arrived with neither levels nor a url to "
                                  "fetch them from, so there was nothing to "
                                  "upload")))
          (t (cancel-fetch (concatenate 'string "texture/" (texture-name frame)))
             (%upload frame nil)))))

(defun bind-texture (name program uniform unit)
  "Bind the texture called NAME to texture UNIT and tell PROGRAM's UNIFORM which
unit that was.

BOTH HALVES OR NEITHER. activeTexture selects the unit the next bindTexture lands
in, and the sampler uniform holds the unit NUMBER, so binding without writing the
uniform reads unit zero and writing without binding reads whatever was there.
Neither is an error and both are black.

The unit is written with uniform1i. A sampler is an int, and uniform1f against
one sets nothing at all."
  (let ((held (texture-named name)))
    (when held
      (let ((gl (context)))
        ((oget gl "activeTexture") (+ (constant :texture0) unit))
        ((oget gl "bindTexture") (oget held "target") (oget held "handle"))
        (set-1i program uniform unit)))))
