(defpackage #:lisp-graphics/gl/texture
  (:use #:cl)
  (:local-nicknames (#:d #:lisp-graphics/data)
                    (#:blob #:lisp-graphics/wire/blob)
                    (#:bulk #:lisp-graphics/gl/bulk)
                    (#:registry #:lisp-graphics/gl/registry)
                    (#:wire #:lisp-graphics/wire/texture))
  (:import-from #:lisp-graphics/gl/png #:png-octets)
  (:documentation "Pictures, declared in the image and sent as a frame.

A PICTURE THAT IS TOO BIG FOR A FRAME DOES NOT GET A BIGGER FRAME. src/wire's
own note about this file's payload said so and this is the answer to it: over
LISP-GRAPHICS/GL/BULK:*LIMIT* octets the levels are registered as one asset and the frame
carries a URL where they were, which a browser caches across reloads,
reconnects and a second tab. Below it nothing changed. What decides is one
number in one file and it is not this one.

A texture is a name, a kind, a size, a texel format, four sampler settings and a
list of levels. It holds no GL object: the image that declares it has no card.

THERE IS NO generateMipmap IN THIS ENGINE AND THERE WILL NOT BE ONE. A chain
arrives here already built, level by level, from lisp-graphics/gl/mip, which says why.
This file only checks that what arrived is a chain and sends it.

EVERY TEXTURE IS CHECKED AT DECLARATION AND ONE THAT FAILS DOES NOT REGISTER.
The checks are the ways a texture is quietly wrong rather than loudly: a level
whose byte count disagrees with its dimensions, a chain that stops short of 1x1,
a mipmap minification filter over a single level. The first reads past what
arrived; the other two are an incomplete texture, which samples black and
reports nothing.

A FORMAT, A FILTER AND A WRAP ARE GL ENUM NAMES AND NOT NUMBERS, the way a
layout's field kind is: the client reads the numbers off a context the server
never holds. The legal sets are written down here so a typo is an error at
declaration and not a black surface at the first draw. The format slot is called
TEXEL and not FORMAT because FORMAT is CL's.")
  (:export #:texture #:deftexture #:textures #:named #:forget
           #:name #:kind #:width #:height #:layers #:levels #:texel
           #:min-filter #:mag-filter #:wrap-s #:wrap-t
           #:payload #:frame #:frames #:untexture-frame
           #:+kinds+ #:+filters+ #:+wraps+ #:+texels+
           #:kind-gl #:filter-gl #:wrap-gl #:mip-filter-p
           #:texel-bytes #:texel-gl #:texel-channels #:texel-element
           #:full-chain #:level-dimensions #:level-bytes #:png-octets))
(in-package #:lisp-graphics/gl/texture)

(defvar *textures* (d:table))

(defparameter +kinds+
  '((:2d "TEXTURE_2D")
    (:2d-array "TEXTURE_2D_ARRAY"))
  "Every kind a texture may be, as (keyword gl-enum). No cube map, because
nothing declares one and an enum nobody sends is one the client cannot resolve.")

(defparameter +filters+
  '((:nearest "NEAREST")
    (:linear "LINEAR")
    (:nearest-mipmap-nearest "NEAREST_MIPMAP_NEAREST")
    (:nearest-mipmap-linear "NEAREST_MIPMAP_LINEAR")
    (:linear-mipmap-nearest "LINEAR_MIPMAP_NEAREST")
    (:linear-mipmap-linear "LINEAR_MIPMAP_LINEAR"))
  "Every filter there is, as (keyword gl-enum).

NEAREST_MIPMAP_LINEAR IS THE DEFAULT MINIFICATION HERE AND THAT IS A CHOICE:
point-sample within a level and blend only between levels. LINEAR within the
level blurs every texel against its neighbours, which on a 64 pixel tile
carrying four letters is the difference between an EXIT sign and a red smear.
Blending between LEVELS is what stops the crawl at distance, and is kept.")

(defparameter +wraps+
  '((:repeat "REPEAT")
    (:clamp-to-edge "CLAMP_TO_EDGE")
    (:mirrored-repeat "MIRRORED_REPEAT"))
  "Every wrap mode, as (keyword gl-enum).")

(defparameter +texels+
  '((:rgba8 4 "RGBA8" "RGBA" "UNSIGNED_BYTE")
    (:rgba32f 16 "RGBA32F" "RGBA" "FLOAT")
    (:rgb8 3 "RGB8" "RGB" "UNSIGNED_BYTE")
    (:r8 1 "R8" "RED" "UNSIGNED_BYTE"))
  "Every texel format, as (keyword bytes internal-enum format-enum type-enum).

BYTES IS WHAT MAKES A LEVEL CHECKABLE: the only thing turning a width, a height
and a layer count into the octets that level must be. All three enums travel:
pairing an internal format with the format and type its pixels arrive in is GL's
own table, not something the client should be made to reinvent.")

(defun %found (key table what)
  (or (assoc key table)
      (error "~s is not a ~a; it must be one of ~{~a~^ ~}"
             key what (mapcar #'first table))))

(defun kind-gl (kind) (second (%found kind +kinds+ "texture kind")))
(defun filter-gl (filter) (second (%found filter +filters+ "filter")))
(defun wrap-gl (wrap) (second (%found wrap +wraps+ "wrap mode")))

(defun mip-filter-p (filter)
  "Whether FILTER reads more than one level, and therefore needs more than one."
  (and (search "MIPMAP" (filter-gl filter)) t))

(defun texel-bytes (texel) (second (%found texel +texels+ "texel format")))
(defun texel-gl (texel) (third (%found texel +texels+ "texel format")))
(defun texel-channels (texel) (fourth (%found texel +texels+ "texel format")))
(defun texel-element (texel) (fifth (%found texel +texels+ "texel format")))

(defclass texture ()
  ((name :initarg :name :reader name)
   (kind :initarg :kind :reader kind)
   (width :initarg :width :reader width)
   (height :initarg :height :reader height)
   (layers :initarg :layers :reader layers)
   (levels :initarg :levels :reader levels)
   (texel :initarg :texel :reader texel)
   (min-filter :initarg :min-filter :reader min-filter)
   (mag-filter :initarg :mag-filter :reader mag-filter)
   (wrap-s :initarg :wrap-s :reader wrap-s)
   (wrap-t :initarg :wrap-t :reader wrap-t)
   (payload :initarg :payload :reader publication))
  (:documentation "Private mip levels and sampling parameters for one picture.
SDL reads the arrays directly. PAYLOAD caches an encoded frame for the
current publisher. Installing a browser publisher after declaration
rebuilds the frame on demand, including any content URL."))

(defmethod print-object ((tx texture) stream)
  (print-unreadable-object (tx stream :type t)
    (format stream "~a ~dx~d ~a ~d layer~:p ~d level~:p"
            (name tx) (width tx) (height tx) (texel-gl (texel tx))
            (layers tx) (length (levels tx)))))

(defun named (name) (d:at (d:all *textures*) name))

(defun textures () (sort (d:vals (d:all *textures*)) #'string< :key #'name))

(defun forget (name)
  "Drop the texture called NAME, and mean it.

horror-lge deleted no GL object at all and its own note about the leak counts
only the meshes. An atlas is half a megabyte on the card and a retexture is a
resend, so the same omission here is a leak per keystroke. Notified as a
declaration is, since a client holding a dropped picture is as wrong as one
holding a stale picture, and NAMED answering nothing is what says which.

THE ASSET GOES WITH IT. A picture whose levels went over HTTP leaves its old
body behind when it is redeclared -- deliberately, so that a client which was
mid-fetch is not handed a 404 by the redefinition -- and a forget is the moment
there is nothing left for that body to be the body of."
  (d:drop! *textures* name)
  (bulk:unship :texture name)
  (registry:changed :texture name))

(defun level-dimensions (width height level)
  "The width and height of LEVEL, halving and never going below one."
  (values (max 1 (ash width (- level))) (max 1 (ash height (- level)))))

(defun full-chain (width height)
  "How many levels a chain from WIDTH by HEIGHT down to 1x1 has, counting the
base. Halved rather than logged: a log in floating point is off by one at a
power of two, and off by one here is a complete texture or a black one."
  (let ((n 1) (w width) (h height))
    (loop :until (and (= 1 w) (= 1 h))
          :do (setf w (max 1 (floor w 2))
                    h (max 1 (floor h 2))
                    n (1+ n)))
    n))

(defun level-bytes (width height layers texel level)
  (multiple-value-bind (w h) (level-dimensions width height level)
    (* w h layers (texel-bytes texel))))

(defun %size (name width height layers kind)
  (unless (and (integerp width) (integerp height) (plusp width) (plusp height))
    (error "texture ~a is ~s by ~s; a size is two whole numbers above zero"
           name width height))
  (unless (and (integerp layers) (plusp layers))
    (error "texture ~a declares ~s layers; that is a whole number above zero"
           name layers))
  (when (and (eq kind :2d) (/= 1 layers))
    (error "texture ~a is a ~a with ~d layers. A plain 2D texture is one image; ~
            layers are what TEXTURE_2D_ARRAY is for, and texImage2D has nowhere ~
            to put the rest"
           name (kind-gl kind) layers)))

(defun %levels (name width height layers texel levels min-filter)
  "Check LEVELS against the dimensions they claim, and answer how many there are.

Every failure here is a silent one at the draw. A level of the wrong length is
read to the end of what its dimensions demand, which is past what was sent; a
chain that stops short, or a mipmap filter over one level, is an incomplete
texture, which samples black with nothing raised anywhere."
  (unless (and levels (listp levels))
    (error "texture ~a declares ~s as its levels; levels are a list of octet ~
            vectors, coarsest last"
           name levels))
  (let ((count (length levels))
        (full (full-chain width height)))
    (unless (or (= count 1) (= count full))
      (error "texture ~a declares ~d level~:p; ~dx~d is either one level on its ~
              own or a full chain of ~d down to 1x1. A chain that stops short ~
              leaves the levels under it undefined, which samples black"
             name count width height full))
    (when (and (= count 1) (mip-filter-p min-filter))
      (error "texture ~a has one level and minifies with ~a, which reads levels ~
              nobody specified. Send the chain or minify with NEAREST or LINEAR"
             name (filter-gl min-filter)))
    (loop :for bytes :in levels
          :for level :from 0
          :do (unless (typep bytes '(vector (unsigned-byte 8)))
                (error "level ~d of texture ~a is ~s; a level is a vector of ~
                        octets"
                       level name (type-of bytes)))
              (let ((want (level-bytes width height layers texel level)))
                (unless (= want (length bytes))
                  (multiple-value-bind (w h)
                      (level-dimensions width height level)
                    (error "level ~d of texture ~a is ~d octets and ~dx~d in ~
                            ~d layer~:p of ~a is ~d. The card reads what the ~
                            dimensions say and not what arrived"
                           level name (length bytes) w h layers
                           (texel-gl texel) want)))))
    count))

(defun %payload (name kind width height layers levels texel
                 min-filter mag-filter wrap-s wrap-t)
  "The frame for one picture, with its levels in it or a URL where they were.

WHICH OF THE TWO IS BULK:SHIP'S TO SAY AND NOT THIS FILE'S. What comes back is
the URL or NIL, and one entry per level either way: the base64 of that level
while the chain rides the socket, and that level's octet count once the chain
rides HTTP. LEVELS is a slot per level in both cases, coarsest last, so the
client splits one body with the same loop it already uploads a chain with and
nothing about a level's size has to be derived from its dimensions."
  (multiple-value-bind (url entries)
      (bulk:shipped :texture name levels #'blob:u8-blob)
    (wire:texture :name name :kind (kind-gl kind) :width width :height height
                  :layers layers :internal (texel-gl texel) :url url
                  :levels entries
                  :channels (texel-channels texel) :element (texel-element texel)
                  :min-filter (filter-gl min-filter)
                  :mag-filter (filter-gl mag-filter)
                  :wrap-s (wrap-gl wrap-s) :wrap-t (wrap-gl wrap-t))))

(defun make-image (name &key (kind :2d) width height (layers 1) levels
                       (texel :rgba8) (min-filter :nearest-mipmap-linear)
                       (mag-filter :nearest) (wrap-s :repeat) (wrap-t :repeat)
                       &allow-other-keys)
  "Validate and copy the levels for a reusable texture revision."
  (kind-gl kind) (wrap-gl wrap-s) (wrap-gl wrap-t) (filter-gl min-filter)
  (when (mip-filter-p mag-filter)
    (error "texture ~a magnifies with ~a. Magnifying is the case where there is ~
            no smaller level to read, so a mipmap mode there is INVALID_ENUM at ~
            the parameter call and nothing at all at the declaration"
           name (filter-gl mag-filter)))
  (%size name width height layers kind)
  (%levels name width height layers texel levels min-filter)
  (setf levels (mapcar #'copy-seq levels))
  (make-instance 'texture
                 :name name :kind kind :width width :height height
                 :layers layers :levels levels :texel texel
                 :min-filter min-filter :mag-filter mag-filter
                 :wrap-s wrap-s :wrap-t wrap-t
                 :payload (bulk:defer (%payload name kind width height layers
                                                levels texel min-filter mag-filter
                                                wrap-s wrap-t))))

(defun texture (name &rest options &key width height levels kind layers texel
                                    min-filter mag-filter wrap-s wrap-t &allow-other-keys)
  "Declare a texture using the dimensions, mip levels and sampling options of RENDER:IMAGE.
Register the new revision after validation succeeds. Notify listeners once."
  (declare (ignore width height levels kind layers texel min-filter mag-filter wrap-s wrap-t))
  (d:keep! *textures* name (apply #'make-image name options))
  (registry:changed :texture name)
  name)

(defmacro deftexture (name &body options)
  `(texture ,name ,@options))

(defun payload (resource)
  "Return this revision's frame for the current asset publisher."
  (bulk:resolve (publication resource)))

(defun frame (name)
  "The frame for the texture called NAME, encoded when it was declared and the
same object every time."
  (payload (or (named name) (error "no texture named ~a is declared" name))))

(defun frames () (mapcar #'payload (textures)))

(defun untexture-frame (name)
  (wire:untexture :name name))
