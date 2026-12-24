(defpackage #:lisp-graphics/client/skin
  (:use #:cl #:jscl/ffi)
  (:import-from #:lisp-graphics/client/js #:complain #:say #:alen #:+true+ #:+false+)
  (:import-from #:lisp-graphics/client/gl #:context #:constant)
  (:import-from #:lisp-graphics/client/texture #:drop-texture #:texture-named
                #:hold-texture)
  (:import-from #:lisp-graphics/wire/frame #:absent-p)
  (:import-from #:lisp-graphics/shared/mix #:mix-floats)
  (:import-from #:lisp-graphics/client/blend #:keep-sample #:frame-samples)
  (:import-from #:lisp-graphics/client/kernel #:define-kernel)
  (:import-from #:lisp-graphics/wire/pose #:pose-skeleton #:pose-joints #:pose-palette
                #:skeleton-name #:skeleton-joints #:palette-texture #:pose-fault
                #:+palette-columns+ #:+palette-floats+)
  (:documentation "The bone palette on the card, and nothing that knows what a
bone is.

THE PALETTE IS A TEXTURE AND NOT AN ARRAY OF MAT4 UNIFORMS. lisp-graphics/wire/pose says
why in full and it is a number in the specification rather than a preference:
WebGL2 guarantees 256 vertex uniform vectors, a mat4 is four of them, and a
single humanoid is past the ceiling before the model matrix is bound. A palette
of N joints is +PALETTE-COLUMNS+ texels wide and N rows high, one row a joint,
and a vertex shader reads a bone with three texelFetch calls down its row.

RGBA32F AND NOT ANYTHING SMALLER. A bone matrix carries world-space translation,
and half floats give ten bits of mantissa: a character thirty metres out
quantises its own limbs to about three centimetres, and the wobble that produces
reads as bad weights rather than as precision. NEAREST both ways and
CLAMP_TO_EDGE both ways, because a float texture is not filterable without an
extension and texelFetch does not filter anyway -- but a sampler left on GL's
own NEAREST_MIPMAP_LINEAR default is an incomplete texture, which samples black
and reports nothing.

THIS FILE UPLOADS AND lisp-graphics/client/texture OWNS. Everything a palette shares with
a picture -- the registry, the deletion, binding it to a unit and telling the
program which unit that was -- is that file's and is called rather than written
again here. What is different is the one thing that has to be: a picture arrives
as base64 octets and a palette arrives as a Float32Array off the wire, and
texImage2D refuses a Uint8Array when the type is FLOAT.

A ROW OF THE RIGHT HEIGHT IS REFILLED AND NOT REPLACED. A pose arrives every
tick, so creating and deleting a texture per pose is a texture allocated and
freed thirty times a second per rig. texSubImage2D over storage that is already
the right shape is the same bytes without the churn. A palette that changed
height, or a name holding something this file did not make -- the placeholder a
game declares so a pass may name the sampler at all -- is dropped through
DROP-TEXTURE, which actually deletes it.

A POSE NAMING A SKELETON THIS CLIENT DOES NOT HOLD IS REFUSED AND NOT UPLOADED.
The rule is lisp-graphics/wire/pose's POSE-FAULT, compiled into both images, so the
question can be asked without a browser. Refusing means the rig stays in
whatever pose it was last given, which is a limb that stopped moving; uploading
against a guess means a palette read at the wrong height, which is a rig folded
to a point.")
  (:export #:accept-skeleton #:accept-pose #:skeleton-held #:forget-skeletons #:advance-poses))
(in-package #:lisp-graphics/client/skin)

(defvar *skeletons* '())
(defvar *poses* '() "Per-texture stream history and interpolation scratch.")

(defvar *said* '())

(defparameter +faults+
  '((:unknown-skeleton . ", which this client does not hold")
    (:joint-count . ", with a joint count its skeleton frame disagrees with")
    (:palette-length . ", whose palette is not a whole number of matrices"))
  "What each of POSE-FAULT's answers means, as the tail of a line naming the
skeleton it happened to.

The keyword is the rule and this is only the paraphrase. The rule lives on the
wire because both images enforce it and a test on either side has to be able to
ask it; a sentence is not something two images can share without one of them
being the authority on how it is worded.

Each of the three is silent if it is let through, which is why none of them is a
warning. An unknown skeleton has no shape to check the floats against. A joint
count that disagrees is the same fault a frame later. A palette that is not a
whole number of matrices leaves the texture's last row undefined, and an
undefined row samples as a bone of zeroes: that limb folds to the origin.")

(defun skeleton-held (name)
  "How many joints this client was told the skeleton called NAME has, or NIL."
  (cdr (assoc name *skeletons* :test #'string=)))

(defun forget-skeletons ()
  (setf *skeletons* '() *said* '() *poses* '()))

(defun accept-skeleton (parsed)
  "A rig this client is being told about: its name and how many joints it has.

The joint count is the whole point of the frame. Without it a palette is a run
of floats whose length is the only clue to its shape, and a pose naming a
skeleton nobody described could only be believed."
  (let ((name (skeleton-name parsed))
        (joints (skeleton-joints parsed)))
    (setf *skeletons* (cons (cons name joints)
                            (remove name *skeletons*
                                    :key #'car :test #'string=))
          *said* (remove name *said* :test #'string=))
    (say (concatenate 'string "skeleton ok: " name))
    name))

(defun %once (name text)
  "Say TEXT the first time NAME goes wrong and never again. A pose arrives every
tick, and thirty identical complaints a second buries the line that mattered
under the same line."
  (unless (member name *said* :test #'string=)
    (setf *said* (cons name *said*))
    (complain text)))

(defun %refused (name fault)
  (%once name
         (concatenate 'string "a pose named skeleton " name
                      (or (cdr (assoc fault +faults+)) " and could not be read")
                      ". It was refused rather than uploaded against a guess, "
                      "so that rig is holding the last pose it was given")))

(defun %sampling (gl target)
  "The four sampler parameters, set every time and never defaulted.

GL's own default minification is NEAREST_MIPMAP_LINEAR, so a texture uploaded
with one level and no parameters set is incomplete and samples black with
nothing reported anywhere."
  ((oget gl "texParameteri") target (constant :texture-min-filter)
   (constant :nearest))
  ((oget gl "texParameteri") target (constant :texture-mag-filter)
   (constant :nearest))
  ((oget gl "texParameteri") target (constant :texture-wrap-s)
   (constant :clamp-to-edge))
  ((oget gl "texParameteri") target (constant :texture-wrap-t)
   (constant :clamp-to-edge)))

(defun %hold (name handle target joints)
  "Put NAME's palette in lisp-graphics/client/texture's registry, so that binding it,
finding it and deleting it are that file's business and not a second copy of it
here. JOINTS is what tells the next pose whether this storage can be refilled.

Held in the texture registry and not one of this file's own, because BIND-TEXTURE
looks there: an uploader keeping its own alist would upload something no pass
could ever bind."
  (let ((held (new #j:Object)))
    (setf (oget held "handle") handle
          (oget held "target") target
          (oget held "layers") 1
          (oget held "joints") joints)
    (hold-texture name held))
  name)

(defun %refillable (name joints)
  "The handle already under NAME when this file made it and it is already JOINTS
rows high, and NIL otherwise. A placeholder a game declared has no joint count
on it, which is exactly right: it is RGBA8 and must be replaced rather than
written over."
  (let ((held (texture-named name)))
    (if (null held)
        nil
        (let ((rows (oget held "joints")))
          (if (and (not (absent-p rows)) (eql rows joints))
              (oget held "handle")
              nil)))))

(defun %fresh (name joints floats)
  (let* ((gl (context))
         (target (constant :texture-2d))
         (handle nil))
    (drop-texture name)
    (setf handle ((oget gl "createTexture")))
    ((oget gl "bindTexture") target handle)
    ((oget gl "texImage2D") target 0 (constant :rgba32f)
     +palette-columns+ joints 0 (constant :rgba) (constant :float) floats)
    (%sampling gl target)
    (%hold name handle target joints)
    (say (concatenate 'string "palette ok: " name))
    name))

(defun %refill (name handle joints floats)
  (let ((gl (context))
        (target (constant :texture-2d)))
    ((oget gl "bindTexture") target handle)
    ((oget gl "texSubImage2D") target 0 0 0 +palette-columns+ joints
     (constant :rgba) (constant :float) floats))
  name)

(defvar *streams* nil)

(defun note-stream (parsed)
  "Track tagged draw and camera messages until the next successful page draw."
  (unless (absent-p (oget parsed "sample"))
    (unless *streams* (setf *streams* (new #j:Object)))
    (setf (oget *streams* (clstring (oget parsed "stream"))) (oget parsed "sample"))))

(defun present-streams ()
  "Publish a detached frame receipt for the same-origin Studio viewport."
  (when *streams*
    (setf (oget #j:window "lgePresented") (#j:JSON:stringify *streams*))))

(defun accept-pose (parsed)
  "One rig's bone palette, on the card under the name its skeleton derives.

Each joint arrives as three affine rows, already multiplied through
the inverse bind. The shader reads three RGBA texels per joint."
  (let* ((name (pose-skeleton parsed))
         (joints (pose-joints parsed))
         (palette (pose-palette parsed))
         (floats (if (absent-p palette) 0 (alen palette)))
         (fault (pose-fault (skeleton-held name) joints floats)))
    (if fault
        (%refused name fault)
        (let* ((texture (palette-texture name))
               (handle (%refillable texture joints)))
          (unless (absent-p (oget parsed "sample"))
            (setf (oget palette "sample") (oget parsed "sample")
                  (oget palette "stream") (oget parsed "stream")))
          (if handle
              (%note-pose texture palette)
              (progn (%fresh texture joints palette)
                     (%note-pose texture palette)))))))

(defun %now () ((oget #j:performance "now")))

(defun %pose-state (name)
  (or (cdr (assoc name *poses* :test #'string=))
      (let ((state (new #j:Object)))
        (setf (oget state "was") #j:null
              (oget state "history") nil
              (oget state "now") #j:null
              (oget state "at") 0
              (oget state "gap") 0
              (oget state "mix") #j:null
              (oget state "done") +true+)
        (setf *poses* (cons (cons name state) *poses*))
        state)))

(defun %note-pose (name palette)
  "Queue PALETTE for batched playback or retain a pair for standalone playback."
  (let* ((state (%pose-state name))
         (now (%now))
         (had (oget state "now")))
    (let ((compatible (and (not (absent-p had)) (= (alen had) (alen palette)))))
      (setf (oget state "gap") (if compatible (- now (oget state "at")) 0)
            (oget state "was") (if compatible had palette)))
    (setf (oget state "history")
          (when (and lisp-graphics/client/net:*in-batch* lisp-graphics/client/blend:*tick-at*)
            (keep-sample (oget state "history") palette))
          (oget state "now") palette
          (oget state "at") now
          (oget state "done") +false+)
    (when (or (absent-p (oget state "mix"))
              (not (eql (alen (oget state "mix")) (alen palette))))
      (setf (oget state "mix") (new #j:Float32Array (alen palette))))
    state))

(defparameter +stream-gap+ 250)

(define-kernel %mix-palette ((out :f32s) (a :f32s) (b :f32s) (w :num))
  (let* ((keep (- 1.0 w)))
    (dotimes (i (length b))
      (setf (aref out i) (+ (* (aref a i) keep) (* (aref b i) w)))))
  (return out))

(defun %shown-pose (state now)
  "A batched pose shares the instance playhead. Standalone messages still
use the last arrival interval, including streams without a view."
  (let ((history (oget state "history")) (gap (oget state "gap")))
    (if history
        (frame-samples history)
        (values (oget state "was") (oget state "now")
                (if (< 0 gap +stream-gap+)
                    (min 1.0 (max 0.0 (/ (- now (oget state "at")) gap)))
                    1.0)))))

(defun advance-poses ()
  "Upload each stream until its newest sample has been drawn in full."
  (let ((now (%now)))
    (dolist (entry *poses*)
      (let* ((name (car entry))
             (state (cdr entry)))
        (unless (clbool (oget state "done"))
          (multiple-value-bind (was palette amount) (%shown-pose state now)
            (let* ((joints (/ (alen palette) +palette-floats+))
                   (handle (%refillable name joints)))
              (when handle
                (when (and *streams* (not (absent-p (oget palette "sample"))))
                  (let ((row (new #j:Object)))
                    (setf (oget row "from") (oget was "sample")
                          (oget row "to") (oget palette "sample")
                          (oget row "mix") amount
                          (oget *streams* (concatenate 'string "pose/" (clstring (oget palette "stream")))) row)))
                (when (and (>= amount 1.0) (eq palette (oget state "now")))
                  (setf (oget state "done") +true+))
                (%refill name handle joints
                         (if (>= amount 1.0) palette
                             (handler-case (%mix-palette (oget state "mix") was palette amount)
                               (error () (mix-floats (oget state "mix") was palette amount (alen palette))))))))))))))

