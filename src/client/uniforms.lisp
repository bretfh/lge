(defpackage #:lge2/client/uniforms
  (:use #:cl #:jscl/ffi)
  (:import-from #:lge2/client/js #:aget #:alen)
  (:import-from #:lge2/client/gl #:set-1i #:set-many #:set-matrices)
  (:import-from #:lge2/wire/uniforms #:uniforms-names #:uniforms-floats
                #:uniforms-ints #:row-of-glsl #:row-components #:row-integer-p
                #:row-call #:row-matrix-p)
  (:documentation "A game's own uniform values, held per pass and written.

The registry is an alist of (pass . frame) rebuilt on write, the way *PROGRAMS*
is in gl.lisp and *TEXTURES* is in texture.lisp. There is no DEFCLASS and no
DEFSTRUCT anywhere in this client and no evidence that JSCL's accessors work.

HELD AND REPLACED, NEVER ACCUMULATED. The wire has no mark for where a tick
begins, so a list that only grew would write every value a game ever sent, in
the order it sent them. The last frame for a pass is what that pass writes on
every frame after it until another arrives, which is what lets a game send a fog
colour once instead of sixty times a second.

NOTHING HERE DECIDES WHETHER A PASS IS REAL. lge2/client/render holds the graph
and does that before it calls HOLD, so this file has one job and the complaint
about a pass nobody declared is made once, in the place that can tell.

THE VALUES ARRIVE AS TWO TYPED ARRAYS AND ARE PASSED THROUGH AS VIEWS ONTO
THEM. SUBARRAY is a view and not a copy, so writing forty uniforms allocates
forty small headers and moves no numbers at all. Nothing is read element by
element anywhere in here, which is the difference between a uniform system that
costs nothing a frame and one that shows up in a profile.")
  (:export #:hold #:forget-uniforms #:write-values))
(in-package #:lge2/client/uniforms)

(defvar *held* '())

(defun forget-uniforms ()
  (setf *held* '()))

(defun hold (pass parsed)
  (setf *held* (cons (cons pass parsed)
                     (remove pass *held* :key #'car :test #'string=))))

(defun %slice (array from n)
  ((oget array "subarray") from (+ from n)))

(defun %signed (ints)
  "The int blob as an Int32Array over the same octets.

There is no i32 blob kind on the wire and there does not need to be one:
u32-blob wrote two's complement and a signed view over those bytes is the
negative numbers back, with nothing converted. uniform1iv wants an Int32Array
and refuses the unsigned one."
  (new #j:Int32Array (oget ints "buffer")))

(defun write-values (name pass unit)
  "The game's own uniforms for PASS, written into program NAME, and the next
free texture unit.

A SAMPLER-TYPED UNIFORM TAKES A UNIT OUT OF THE SHARED COUNTER and is written
with the unit it was given, never with a number the frame carried. A unit is the
client's to hand out because the client is the only side that knows what else is
already bound; a game choosing its own would collide with the target samplers
that follow it, and both would read whichever picture landed there last.

Everything else goes through the vector form of its setter, one call whatever
the count, because uniform3fv writes a single vec3 exactly as it writes nine. A
row naming a type this build does not know is skipped rather than guessed at:
one uniform not written is a value that did not move, and a guess is a call into
GL with the wrong arity.

THE ROW'S NAME IS PASSED ON AS THE JS STRING IT ARRIVED AS. It was CLSTRING'd
here and handed to the setters, which hand it to LGE2/CLIENT/GL:LOCATION -- and
a JSCL string is an array of characters, so every lookup down that path either
compared it character by character or joined it back into a JS string, once per
uniform per pass per frame. Nothing between here and that property lookup reads
it as a Lisp string."
  (let ((held (cdr (assoc pass *held* :test #'string=)))
        (at unit))
    (if (null held)
        at
        (let ((rows (uniforms-names held))
              (floats (uniforms-floats held))
              (ints (%signed (uniforms-ints held))))
          (dotimes (i (alen rows) at)
            (let* ((row (aget rows i))
                   (which (oget row "name"))
                   (found (row-of-glsl (clstring (oget row "type"))))
                   (from (oget row "offset"))
                   (n (and found (* (oget row "count") (row-components found)))))
              (cond ((null found) nil)
                    ((null (row-call found))
                     (set-1i name which at)
                     (setf at (+ at 1)))
                    ((row-matrix-p found)
                     (set-matrices name which (row-call found)
                                   (%slice floats from n)))
                    (t (set-many name which (row-call found)
                                 (%slice (if (row-integer-p found) ints floats)
                                         from n))))))))))
