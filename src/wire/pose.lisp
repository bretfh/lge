(defpackage #:lge2/wire/pose
  (:use #:cl #:lge2/wire/frame)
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
uniform count; lge2/gl/program's *PRECISION* has declared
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

No :LOCAL-NICKNAMES: the client loads this file.")
  (:export #:pose #:pose-skeleton #:pose-clip #:pose-joints #:pose-palette
           #:skeleton #:skeleton-name #:skeleton-joints #:skeleton-names))
(in-package #:lge2/wire/pose)

(defframe pose ()
  (skeleton :string)
  (clip :string)
  (joints :int)
  (palette :f32-blob))

(defframe skeleton ()
  (name :string)
  (joints :int)
  (names :vector))
