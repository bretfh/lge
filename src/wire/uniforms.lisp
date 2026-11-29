(defpackage #:lge2/wire/uniforms
  (:use #:cl #:lge2/wire/frame)
  (:documentation "A game's own uniform values, for one object and every pass that reads it, in one frame.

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
  (:export #:uniforms #:uniforms-passes #:uniforms-names #:uniforms-floats
           #:uniforms-ints #:uniforms-key #:uniforms-block
           #:rows #:rows-passes #:rows-names #:rows-key #:uniforms-seq
           #:patch #:patch-seq #:patch-base #:patch-at #:patch-floats #:patch-ints #:patch-key
           #:+types+ #:type-row #:row-of-glsl
           #:row-glsl #:row-components #:row-integer-p #:row-call
           #:row-matrix-p))
(in-package #:lge2/wire/uniforms)

(defun uniforms-block (passes)
  "PASSES as one name, joined with commas in the order given.

ONE OBJECT, HOWEVER MANY PASSES READ IT. The frame is built from the object's
class and not from any pass, so four passes reading one object were four copies
of one frame under four keys, and a light flickering sent the block four times
a tick. The passes that share an object name the block, on both sides, from the
frame's own list; a game that rewires a pass to another object makes a new name
and the page follows it."
  ;; Retain the wire spelling, including the historical omission of leading
  ;; empty names. Allocate once: growing OUT for every pass is quadratic for
  ;; the thousands of passes sharing a world uniform block.
  (let ((names passes) (size 0) (at 0))
    (do () ((or (null names) (plusp (length (car names)))))
      (setf names (cdr names)))
    (dolist (name names) (incf size (1+ (length name))))
    (let ((out (make-string (max 0 (1- size)))))
      (dolist (name names out)
        (unless (zerop at)
          (setf (char out at) #\,)
          (incf at))
        (replace out name :start1 at)
        (incf at (length name))))))

(defun uniforms-key (passes)
  "The one slot a client holds the values in for the object PASSES read."
  (concatenate 'string "uniforms/" (uniforms-block passes)))

(defun rows-key (passes)
  "The one slot a client holds the row table for the block PASSES read.

ITS OWN KEY, AND THAT IS THE WHOLE MECHANISM. The names, types, counts and
offsets cannot change while the shader stands, and LGE2/SERVE/ECHO already
declines to send a client bytes it is holding: given a key of their own the row
table goes out once, again when the shader is redeclared, and again to a page
that reconnects, and never on a tick. It was 45 per cent of every uniforms frame
and the frame goes out fifty times a second."
  (concatenate 'string "uniform-rows/" (uniforms-block passes)))

(defframe rows ()
  (passes :vector)
  (names :raw))

(defframe uniforms ()
  (passes :vector)
  (floats :f32-blob)
  (ints :u32-blob)
  (seq :int))

(defframe patch ()
  (seq :int)
  (base :int)
  (at :u32-blob)
  (floats :f32-blob)
  (ints :u32-blob))

(defun patch-key (passes)
  (concatenate 'string "uniform-patch/" (uniforms-block passes)))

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
