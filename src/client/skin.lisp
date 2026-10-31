(defpackage #:lge2/client/skin
  (:use #:cl #:jscl/ffi)
  (:import-from #:lge2/client/js #:complain #:say #:alen #:+true+ #:+false+)
  (:import-from #:lge2/client/gl #:context #:constant)
  (:import-from #:lge2/client/texture #:drop-texture #:texture-named
                #:hold-texture)
  (:import-from #:lge2/wire/frame #:absent-p)
  (:import-from #:lge2/shared/mix #:mix-floats)
  (:import-from #:lge2/wire/pose #:pose-skeleton #:pose-joints #:pose-palette
                #:skeleton-name #:skeleton-joints #:palette-texture #:pose-fault
                #:+palette-columns+ #:+palette-floats+)
  (:documentation "The bone palette on the card, and nothing that knows what a
bone is.

THE PALETTE IS A TEXTURE AND NOT AN ARRAY OF MAT4 UNIFORMS. lge2/wire/pose says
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

THIS FILE UPLOADS AND lge2/client/texture OWNS. Everything a palette shares with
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
The rule is lge2/wire/pose's POSE-FAULT, compiled into both images, so the
question can be asked without a browser. Refusing means the rig stays in
whatever pose it was last given, which is a limb that stopped moving; uploading
against a guess means a palette read at the wrong height, which is a rig folded
to a point.")
  (:export #:accept-skeleton #:accept-pose #:skeleton-held #:forget-skeletons #:advance-poses))
(in-package #:lge2/client/skin)

(defvar *skeletons* '())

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
  (setf *skeletons* '() *said* '()))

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
  "Put NAME's palette in lge2/client/texture's registry, so that binding it,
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

(defun accept-pose (parsed)
  "One rig's bone palette, on the card under the name its skeleton derives.

Sixteen floats a joint arrive already multiplied through the inverse bind. This
file holds no keyframes, does not know what a clip is, and never asks what any
of the numbers mean: the palette goes up as four texels a row and a shader reads
them."
  (let* ((name (pose-skeleton parsed))
         (joints (pose-joints parsed))
         (palette (pose-palette parsed))
         (floats (if (absent-p palette) 0 (alen palette)))
         (fault (pose-fault (skeleton-held name) joints floats)))
    (if fault
        (%refused name fault)
        (let* ((texture (palette-texture name))
               (handle (%refillable texture joints)))
          (if handle
              (%note-pose texture palette)
              (progn (%fresh texture joints palette)
                     (%note-pose texture palette)))))))

(defvar *poses* '()
  "Palette texture name to what is known about its last two poses: WAS and NOW,
the palettes; AT, when NOW arrived; GAP, the arrival before that to AT; MIX,
the scratch the frame between them is written into; DONE, whether NOW has been
shown whole.")

(defun %now () ((oget #j:performance "now")))

(defun %pose-state (name)
  (or (cdr (assoc name *poses* :test #'string=))
      (let ((state (new #j:Object)))
        (setf (oget state "was") #j:null
              (oget state "now") #j:null
              (oget state "at") 0
              (oget state "gap") 0
              (oget state "mix") #j:null
              (oget state "done") +true+)
        (setf *poses* (cons (cons name state) *poses*))
        state)))

(defun %note-pose (name palette)
  "Remember PALETTE as the newest pose for NAME, and the one before it."
  (let* ((state (%pose-state name))
         (now (%now))
         (had (oget state "now")))
    (unless (absent-p had) (setf (oget state "gap") (- now (oget state "at"))))
    (setf (oget state "was") (if (absent-p had) palette had)
          (oget state "now") palette
          (oget state "at") now
          (oget state "done") +false+)
    (when (or (absent-p (oget state "mix"))
              (not (eql (alen (oget state "mix")) (alen palette))))
      (setf (oget state "mix") (new #j:Float32Array (alen palette))))
    state))

(defparameter +stream-gap+ 250)

(defun advance-poses ()
  "Every palette with a newer pose than the one on the card: the frame between
the last two, uploaded, until the newest has been shown whole.

ONE ARRIVAL BEHIND, LIKE THE EYE. A rig posed twenty or thirty times a second
and drawn sixty would step; drawn from the previous pose towards the latest over
the time the latest took to arrive, it moves every frame and reaches each pose
exactly when the next one is due. Nothing is uploaded once a pose has been shown
whole, so a rig that stopped costs nothing a frame."
  (let ((now (%now)))
    (dolist (entry *poses*)
      (let* ((name (car entry))
             (state (cdr entry)))
        (unless (clbool (oget state "done"))
          (let* ((gap (oget state "gap"))
                 (amount (if (< 0 gap +stream-gap+)
                             (min 1.0 (max 0.0 (/ (- now (oget state "at")) gap)))
                             1.0))
                 (palette (oget state "now"))
                 (joints (/ (alen palette) +palette-floats+))
                 (handle (%refillable name joints)))
            (when handle
              (when (>= amount 1.0) (setf (oget state "done") +true+))
              (%refill name handle joints
                       (if (>= amount 1.0)
                           palette
                           (mix-floats (oget state "mix") (oget state "was")
                                       palette amount (alen palette)))))))))))

