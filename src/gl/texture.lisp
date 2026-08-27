(defpackage #:lge2/gl/texture
  (:use #:cl)
  (:local-nicknames (#:d #:lge2/data)
                    (#:blob #:lge2/wire/blob)
                    (#:registry #:lge2/gl/registry)
                    (#:wire #:lge2/wire/texture))
  (:documentation "Pictures, declared in the image and sent as a frame.

A texture is a name, a kind, a size, a texel format, four sampler settings and a
list of levels. It holds no GL object: the image that declares it has no card.

THERE IS NO generateMipmap IN THIS ENGINE AND THERE WILL NOT BE ONE. Every level
is built here and sent. horror-lge wrote down what the other way costs:
box-filtering a cut surface's alpha averages its holes away, so a railing turns
solid at distance and splits back into bars as you walk up to it, and none of it
is an error -- the fence is simply a different substance a hundred metres out.
generateMipmap is that box filter with no way to say otherwise, so the chain is
built by MIPS, which rescales each level's alpha to hold the coverage the base
had. It costs bytes on the wire; a cutout stays a cutout.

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
           #:full-chain #:level-dimensions #:level-bytes
           #:mips #:halve #:coverage #:*cutout* #:png-octets))
(in-package #:lge2/gl/texture)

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
   (payload :initarg :payload :reader payload))
  (:documentation "One picture, with the frame that carries it already built.

PAYLOAD IS THE ENCODED FRAME AND IT IS BUILT ONCE, HERE, for the reason a mesh's
is: horror-lge re-encoded a chunk every time it entered a player's resident set,
0.46 seconds on the websocket handler thread, and again on every re-entry.
Base64 over a level is a function of that level alone."))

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
holding a stale picture, and NAMED answering nothing is what says which."
  (d:drop! *textures* name)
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
  (wire:texture :name name :kind (kind-gl kind) :width width :height height
                :layers layers :internal (texel-gl texel)
                :levels (coerce (mapcar #'blob:u8-blob levels) 'vector)
                :channels (texel-channels texel) :element (texel-element texel)
                :min-filter (filter-gl min-filter)
                :mag-filter (filter-gl mag-filter)
                :wrap-s (wrap-gl wrap-s) :wrap-t (wrap-gl wrap-t)))

(defun texture (name &key (kind :2d) width height (layers 1) levels
                       (texel :rgba8) (min-filter :nearest-mipmap-linear)
                       (mag-filter :nearest) (wrap-s :repeat) (wrap-t :repeat)
                       &allow-other-keys)
  "Declare NAME as a picture: WIDTH by HEIGHT by LAYERS of TEXEL, whose LEVELS
are octet vectors coarsest last, sampled under the two filters and the two wraps.

Answers the name, as every registering function here does. Redeclaring replaces
and re-encodes, which is what a texture being edited from the REPL wants. The
notification follows the KEEP!, so a texture that fails a check notifies nothing."
  (kind-gl kind) (wrap-gl wrap-s) (wrap-gl wrap-t) (filter-gl min-filter)
  (when (mip-filter-p mag-filter)
    (error "texture ~a magnifies with ~a. Magnifying is the case where there is ~
            no smaller level to read, so a mipmap mode there is INVALID_ENUM at ~
            the parameter call and nothing at all at the declaration"
           name (filter-gl mag-filter)))
  (%size name width height layers kind)
  (%levels name width height layers texel levels min-filter)
  (d:keep! *textures* name
           (make-instance 'texture
                          :name name :kind kind :width width :height height
                          :layers layers :levels levels :texel texel
                          :min-filter min-filter :mag-filter mag-filter
                          :wrap-s wrap-s :wrap-t wrap-t
                          :payload (%payload name kind width height layers
                                             levels texel min-filter mag-filter
                                             wrap-s wrap-t)))
  (registry:changed :texture name)
  name)

(defmacro deftexture (name &body options)
  `(texture ,name ,@options))

(defun frame (name)
  "The frame for the texture called NAME, encoded when it was declared and the
same object every time."
  (payload (or (named name) (error "no texture named ~a is declared" name))))

(defun frames () (mapcar #'payload (textures)))

(defun untexture-frame (name)
  (wire:untexture :name name))

(defparameter *cutout* 0.22
  "Alpha below which a texel is a hole rather than a colour. Here rather than in
a game's config because MIPS preserves coverage against this exact number: a
shader that discards at a different one gets a chain held to the wrong one.")

(defun coverage (bytes at n &optional (cutout *cutout*))
  "The fraction of N RGBA texels from octet AT whose alpha passes CUTOUT."
  (let ((hit 0)
        (cut (* 255.0 cutout)))
    (dotimes (k n (/ (float hit 1.0) n))
      (when (>= (aref bytes (+ at (* k 4) 3)) cut) (incf hit)))))

(defun halve (src width height layers)
  "One level down: a plain box filter over each 2x2 of RGBA, every channel alike.
Answers the octets, the new width and the new height. This is what
generateMipmap does and what MIPS exists to correct; an odd dimension clamps
rather than reading past its row."
  (let* ((w (max 1 (floor width 2)))
         (h (max 1 (floor height 2)))
         (out (make-array (* layers w h 4) :element-type '(unsigned-byte 8))))
    (dotimes (l layers (values out w h))
      (let ((sbase (* l width height 4))
            (dbase (* l w h 4)))
        (dotimes (y h)
          (dotimes (x w)
            (dotimes (c 4)
              (let ((sum 0))
                (dotimes (dy 2)
                  (dotimes (dx 2)
                    (let ((sy (min (1- height) (+ (* 2 y) dy)))
                          (sx (min (1- width) (+ (* 2 x) dx))))
                      (incf sum (aref src (+ sbase (* sy width 4)
                                             (* sx 4) c))))))
                (setf (aref out (+ dbase (* y w 4) (* x 4) c))
                      (floor sum 4))))))))))

(defun %scaled (alpha k)
  "ALPHA times K as the octet it will be stored as."
  (min 255 (round (* k alpha))))

(defun %passing (bytes at n k cut)
  "The fraction of N alphas from AT that would pass CUT once scaled by K."
  (let ((hit 0))
    (dotimes (p n (/ (float hit 1.0) n))
      (when (>= (%scaled (aref bytes (+ at (* p 4) 3)) k) cut) (incf hit)))))

(defun %rescale (bytes width height layers targets cutout)
  "Scale each layer's alpha until the fraction passing CUTOUT is TARGETS again.

WITHOUT THIS A CUT SURFACE CHANGES SUBSTANCE WITH DISTANCE. Box-filtering alpha
averages a railing's bars and gaps toward one half, and against a cutout of 0.22
one half passes everywhere: the fence is a solid panel a hundred metres out.

A bisection on the multiplier and not a formula: what is solved for is the count
of texels over a threshold after a clamp to 255, a step function with no inverse
to write down. A layer whose base was entirely solid or entirely cut is left
alone, because no multiplier moves a coverage of one or of zero.

THE SEARCH ASKS ABOUT THE OCTET THAT WILL BE WRITTEN AND NOT ABOUT THE PRODUCT,
and answers with whichever end of the bracket lands nearer the target rather
than the midpoint between them. Both are the same bug: bisection converges ON
the boundary, where an alpha times the multiplier is the cutout to within a
rounding, so rounding the wrong way there takes the whole layer across at once.
On a 64 pixel diagonal cutout that turned a level holding 0.333 into 0.000."
  (let ((n (* width height))
        (cut (* 255.0 cutout)))
    (dotimes (l layers bytes)
      (let ((at (* l n 4))
            (target (nth l targets))
            (lo 0.05)
            (hi 12.0))
        (when (and target (< 0.001 target 0.999))
          (dotimes (step 24)
            (let ((k (/ (+ lo hi) 2.0)))
              (if (> (%passing bytes at n k cut) target)
                  (setf hi k)
                  (setf lo k))))
          (let ((k (if (< (abs (- (%passing bytes at n lo cut) target))
                          (abs (- (%passing bytes at n hi cut) target)))
                       lo
                       hi)))
            (dotimes (p n)
              (setf (aref bytes (+ at (* p 4) 3))
                    (%scaled (aref bytes (+ at (* p 4) 3)) k)))))))))

(defun mips (base width height &key (layers 1) (cutout *cutout*))
  "BASE and every level below it down to 1x1, coarsest last, ready for LEVELS.

RGBA8 only, because alpha is the whole point of it. Each level is halved with a
box filter and its alpha then rescaled to hold the coverage the base had, which
is the one thing generateMipmap cannot be asked to do.

The target is measured once, off the base, and every level held to it: level by
level would compound, each preserving the coverage of the one above."
  (let* ((n (* width height))
         (targets (loop :for l :below layers
                        :collect (coverage base (* l n 4) n cutout)))
         (current base)
         (w width)
         (h height)
         (out (list base)))
    (loop :until (and (= 1 w) (= 1 h))
          :do (multiple-value-setq (current w h) (halve current w h layers))
              (%rescale current w h layers targets cutout)
              (push current out))
    (nreverse out)))

(defun png-octets (path)
  "The PNG at PATH as RGBA8 octets, and its width and height.

Octets and not an image: what a texture holds is bytes. Grey and RGB widen to
RGBA with an opaque alpha, since a source with no alpha channel is an opaque
source and not an error. Sixteen bits a channel is refused, never narrowed."
  (let* ((image (opticl:read-png-file path))
         (dims (array-dimensions image))
         (height (first dims))
         (width (second dims))
         (channels (if (cddr dims) (third dims) 1))
         (out (make-array (* width height 4)
                          :element-type '(unsigned-byte 8))))
    (unless (subtypep (array-element-type image) '(unsigned-byte 8))
      (error "~a is ~s a channel; a texture is eight bit octets"
             path (array-element-type image)))
    (dotimes (y height (values out width height))
      (dotimes (x width)
        (let ((at (* 4 (+ (* y width) x))))
          (flet ((channel (c) (if (cddr dims) (aref image y x c) (aref image y x))))
            (setf (aref out at) (channel 0)
                  (aref out (+ at 1)) (if (< channels 3) (channel 0) (channel 1))
                  (aref out (+ at 2)) (if (< channels 3) (channel 0) (channel 2))
                  (aref out (+ at 3)) (cond ((= channels 2) (channel 1))
                                            ((= channels 4) (channel 3))
                                            (t 255)))))))))
