(defpackage #:lge2/wire/uniforms
  (:use #:cl #:lge2/wire/frame)
  (:documentation "A game's own uniform values, for one pass, in one frame.

TWO BLOBS AND NOT ONE. uniform1fv reads a Float32Array and uniform1iv reads an
Int32Array, and a call handed the wrong one is a TypeError inside a draw rather
than a picture. lge2/wire/frame's DECODE already produces the right view per
blob kind -- an :F32-BLOB arrives as a Float32Array and a :U32-BLOB as a
Uint32Array -- so splitting the numbers by which call will read them is how the
client gets a typed array it can pass straight through, with no per-element
copy anywhere on either side.

THE INTEGERS TRAVEL AS UNSIGNED AND ARE READ AS SIGNED. There is no i32 blob
kind and there does not need to be one: u32-blob writes two's complement octets
and an Int32Array laid over those same octets is the negative numbers back.
Nothing is converted; one view is exchanged for another over the one buffer.

NAMES IS A VECTOR OF {name, type, count, offset} AND NOT A PARALLEL LIST OF
FOUR. The client walks it once per pass and needs all four of a row together:
which uniform, which setter, how many elements, and where in its blob the first
number is. TYPE is the GLSL spelling -- vec3, mat4, sampler2D -- because a name
is something both sides can check and an index into a table is not, and +TYPES+
below is the one place that name, its element count, its blob and its setter are
written down.")
  (:export #:uniforms #:uniforms-pass #:uniforms-names #:uniforms-floats
           #:uniforms-ints #:uniforms-key
           #:+types+ #:type-row #:row-of-glsl
           #:row-glsl #:row-components #:row-integer-p #:row-call
           #:row-matrix-p))
(in-package #:lge2/wire/uniforms)

(defun uniforms-key (pass)
  "The one slot a client holds PASS's uniform values in.

Per pass, because ACCEPT-UNIFORMS holds them per pass and replaces rather than
accumulates. This is the key most games send most often: a shading list goes out
every tick whether a slot moved or not, and a game whose fog colour is set once
and left pays for it thirty times a second without one."
  (concatenate 'string "uniforms/" pass))

(defframe uniforms ()
  (pass :string)
  (names :raw)
  (floats :f32-blob)
  (ints :u32-blob))

(defparameter +types+
  '((:float "float" 1 nil "uniform1fv" nil)
    (:vec2 "vec2" 2 nil "uniform2fv" nil)
    (:vec3 "vec3" 3 nil "uniform3fv" nil)
    (:vec4 "vec4" 4 nil "uniform4fv" nil)
    (:int "int" 1 t "uniform1iv" nil)
    (:ivec2 "ivec2" 2 t "uniform2iv" nil)
    (:ivec3 "ivec3" 3 t "uniform3iv" nil)
    (:ivec4 "ivec4" 4 t "uniform4iv" nil)
    (:mat3 "mat3" 9 nil "uniformMatrix3fv" t)
    (:mat4 "mat4" 16 nil "uniformMatrix4fv" t)
    (:sampler-2d "sampler2D" 1 t nil nil)
    (:sampler-2d-array "sampler2DArray" 1 t nil nil))
  "Every uniform type there is, as (keyword glsl components integerp call
matrixp). A slot declaring one that is not here does not compile, which is the
point of writing the list down, the way lge2/gl/layout's +KINDS+ and
lge2/gl/texture's +TEXELS+ are written down.

COMPONENTS IS WHAT MAKES A VALUE CHECKABLE: the only thing turning a declared
type and a count into how many numbers the slot must hold, so a vec3 given two
of them is refused where it was declared instead of read past on the card.

THE CALL IS THE VECTOR FORM IN EVERY CASE. uniform3fv writes a single vec3
exactly as it writes nine of them, so there is one path through the client and
not a scalar one beside an array one that can disagree.

A SAMPLER HAS NO CALL, AND THAT IS THE ENTRY THE CLIENT DISPATCHES ON. A sampler
does not carry a value from the game at all: it holds a texture unit, and a unit
is the client's to hand out because the client is the only side that knows what
else is already bound.")

(defun type-row (type)
  (or (assoc type +types+)
      (error "~s is not a uniform type; it must be one of ~{~a~^ ~}"
             type (mapcar #'first +types+))))

(defun row-of-glsl (text)
  "The row whose GLSL spelling is TEXT, or NIL. Answers NIL rather than raising
because this is the client's way in, and a frame naming a type this build does
not know is one line in the console and one uniform skipped, not a dead frame."
  (dolist (row +types+ nil)
    (when (string= text (second row)) (return row))))

(defun row-glsl (row) (second row))

(defun row-components (row) (third row))

(defun row-integer-p (row) (fourth row))

(defun row-call (row) (fifth row))

(defun row-matrix-p (row) (sixth row))
