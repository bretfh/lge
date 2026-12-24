(defpackage #:lisp-graphics/wire/pose
  (:use #:cl #:lisp-graphics/wire/frame)
  (:documentation "A skeleton the client is told about, and the bone palette it
is posed with.

THE PALETTE IS A BLOB AND NOT AN ARRAY OF MAT4 UNIFORMS, and the reason is a
number in the specification rather than a preference. WebGL2 guarantees only 256
vertex uniform vectors -- MAX_VERTEX_UNIFORM_VECTORS may be larger on a given
card and may not, and a renderer that only runs where it is larger is a renderer
that does not run. A mat4 is four vectors, so 256 is sixty-four bones with the
model matrix, the view-projection, the light and every other uniform still to be
bound, which means the real ceiling is somewhere in the fifties and nobody knows
where. A single humanoid is already past it. The palette is therefore destined
for a texture, sampled per vertex, where the ceiling is texture size rather than
uniform count; lisp-graphics/gl/program's *PRECISION* has declared
precision highp sampler2DArray since before anything needed it, so the shader
side is already in the right state for this.

Highp and not mediump is part of the same decision. A mediump float is
guaranteed only ten bits of mantissa, and a bone matrix carries world-space
translation: at ten bits a character thirty metres from the origin quantises its
own limbs to about three centimetres, and the wobble that produces looks like
bad skinning weights rather than like precision.

THE PALETTE IS SENT AND THE CLIP IS NOT EVALUATED IN THE BROWSER. What crosses
is the answer, sixteen floats per joint, already multiplied through the
inverse bind. The client holds no keyframes, no interpolation and no notion of
what a clip is, exactly as it holds no shader source: it draws what arrives.

The SKELETON frame is what makes a POSE readable. A palette on its own is a run
of floats whose length is the only clue to what it describes; the skeleton frame
names the joints once so a client, an inspector or a recording can say which
bone moved. It has to reach a client before any POSE naming it, for the same
reason RENDER precedes MESH: a frame naming something the client does not hold
is dropped, and a dropped pose is a character in its bind pose rather than an
error.

THE SHAPE OF THE TEXTURE AND THE REASONS A POSE IS REFUSED ARE DECLARED HERE
AND NOWHERE ELSE. Both images need them and neither may guess: the game
declares a placeholder of that shape and the browser replaces it with the real
floats, so a width the two sides disagreed about is a rig reading its second
joint out of its first one's translation, which is a fold rather than an error.
PALETTE-TEXTURE is the same reasoning about the name.

No :LOCAL-NICKNAMES: the client loads this file.")
  (:export #:pose #:pose-skeleton #:pose-clip #:pose-joints #:pose-palette
           #:skeleton #:skeleton-name #:skeleton-joints #:skeleton-names
           #:palette-texture #:pose-fault
           #:+palette-floats+ #:+palette-columns+
           #:pack-palette))
(in-package #:lisp-graphics/wire/pose)

(defframe pose ()
  (skeleton :string)
  (clip :string)
  (joints :int)
  (palette :f32-blob))

(defframe skeleton ()
  (name :string)
  (joints :int)
  (names :vector))

(defparameter +palette-floats+ 12
  "How many floats one joint contributes to a palette on the wire: the three
rows of an affine matrix, four floats each. The fourth row is (0 0 0 1) for
every bone there is and is not sent; lisp-graphics/gl/skin still composes in sixteen,
which it calls +MATRIX-FLOATS+, and PACK-PALETTE is the one place the two meet.
Said here on the side of the wire that has never heard of a skeleton: the
client checks a palette's length against the joint count it was told about, and
it cannot reach the image that built it.")

(defparameter +palette-columns+ 3
  "How many texels one joint occupies: three RGBA32F texels, one a row of its
affine matrix. A palette of N joints is therefore +PALETTE-COLUMNS+ wide and N
high, one row a joint, and the vertex shader reads a bone with three texelFetch
calls down one row and stands the columns back up. A row per joint means the
row index IS the joint index, so a shader indexes bones with the number it
already has.")

#-jscl-target
(defun pack-palette (matrices joints &optional out)
  "MATRICES, sixteen floats a joint column-major as lisp-graphics/gl/skin composes them,
as the twelve a joint the wire carries: rows 0, 1 and 2 of each, in row order."
  (let ((out (or out (make-array (* +palette-floats+ joints)
                                 :element-type 'single-float))))
    (dotimes (j joints out)
      (dotimes (r 3)
        (dotimes (c 4)
          (setf (aref out (+ (* j +palette-floats+) (* r 4) c))
                (aref matrices (+ (* j 16) (* c 4) r))))))))

(defun palette-texture (skeleton)
  "The name SKELETON's palette is held under on the card.

Derived and not declared, because both sides need it and neither may invent it:
a game names it to bind a sampler to it and the browser names it to replace what
is under it, and a name spelled twice is a name that can be spelled two ways.
The colon keeps it out of the space of names a game picks for its own pictures."
  (concatenate 'string "palette:" skeleton))

(defun pose-fault (held joints floats)
  "Why a pose must not reach the card, or NIL when it may. HELD is the joint
count the receiver holds for the skeleton the pose names, or NIL for a skeleton
it holds nothing about.

A KEYWORD AND NOT A SENTENCE, so this is one rule compiled into both images
rather than a rule on one side and a paraphrase on the other. The receiver turns
it into something a person reads, and a test on either side can ask the question
without a browser.

Each of the three is silent if it is let through. An unknown skeleton has no
shape to check the floats against, so the palette would be uploaded at whatever
height its length implied and every bone after the first would be read out of
the wrong row. A joint count disagreeing with the skeleton is the same fault
arriving one frame later. A palette that is not a whole number of matrices
leaves the last row of the texture undefined, which samples as a bone of zeroes:
a limb collapsed to the origin, and nothing anywhere saying why."
  (cond ((null held) :unknown-skeleton)
        ((not (eql held joints)) :joint-count)
        ((not (eql floats (* +palette-floats+ joints))) :palette-length)
        (t nil)))
