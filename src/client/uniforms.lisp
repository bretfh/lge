(defpackage #:lge2/client/uniforms
  (:use #:cl #:jscl/ffi)
  (:import-from #:lge2/client/js #:aget #:alen)
  (:import-from #:lge2/wire/frame #:absent-p)
  (:import-from #:lge2/client/gl #:set-1i #:set-many #:set-matrices)
  (:import-from #:lge2/wire/uniforms #:uniforms-floats
                #:uniforms-ints #:row-of-glsl #:row-components #:row-integer-p
                #:row-call #:row-matrix-p
                #:uniforms-passes #:rows-passes #:rows-names
                #:uniforms-block #:uniforms-seq
                #:patch-passes #:patch-base #:patch-at #:patch-floats)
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
  (:export #:hold #:patch-held #:forget-uniforms #:write-values #:passes-of #:accept-rows #:page-uniform))
(in-package #:lge2/client/uniforms)

(defvar *page-values* (new #j:Object))

(defun page-uniform (pass which call floats)
  (let ((had (oget *page-values* pass)))
    (when (eq had #j:undefined)
      (setf had (new #j:Object) (oget *page-values* pass) had))
    (setf (oget had which) (list call floats))))

(defun %page-values (name pass)
  (let ((mine (oget *page-values* pass)))
    (unless (eq mine #j:undefined)
      (let ((keys (#j:Object:keys mine)))
        (dotimes (i (oget keys "length"))
          (let* ((which (aget keys i)) (entry (oget mine which)))
            (set-many name which (first entry) (second entry))))))))

(defvar *held-at* (new #j:Object)
  "INDEXES ONTO THE TWO ABOVE. Both are read once per pass per frame and both
were ASSOC with STRING=, which in JSCL walks the alist and then the name a
character at a time.")
(defvar *reads-at* (new #j:Object)
  "The index onto *READS*; see *HELD-AT*.")

(defvar *rows-at* (new #j:Object)
  "THE ROW TABLE, PER BLOCK, HELD UNTIL THE SHADER IS REDECLARED. It arrives on
its own key and not on every values frame; see LGE2/WIRE/UNIFORMS:ROWS-KEY.")

(defun %at (table key)
  (let ((found (oget table key)))
    (if (eq found #j:undefined) nil found)))

(defun %row-type (row)
  "ROW's decoded type, worked out once and kept on the row itself.

THE TYPE OF A ROW NEVER CHANGES. This was (ROW-OF-GLSL (CLSTRING (OGET ROW
\"type\"))) in the write loop -- a JS-to-Lisp string build and then a walk of
+TYPES+ comparing character by character -- once per uniform per pass per
frame. The compound sends about a hundred and seventy rows a block, most of them
the thirty-two light slots, and Chrome's profiler put CHAR= at 7.60 ms and
STRING= at 6.63 ms of a 30 ms frame.

The rows arrive as JS objects and are held until replaced, so the memo lives and
dies with the frame that carried it. NULL and not NIL for a type this build does
not know, because OGET answers UNDEFINED for a property never set and NIL is a
legitimate answer here."
  (let ((held (oget row "$rowtype")))
    (cond ((eq held #j:undefined)
           (let ((found (row-of-glsl (clstring (oget row "type")))))
             (setf (oget row "$rowtype") (if found found #j:null))
             found))
          ((eq held #j:null) nil)
          (t held))))

(defun forget-uniforms ()
  (setf *held-at* (new #j:Object) *reads-at* (new #j:Object)
        *rows-at* (new #j:Object)))

(defun accept-rows (parsed)
  "The row table for one block, which stands until the shader is redeclared."
  (let ((block (uniforms-block (passes-of parsed))))
    (setf (oget *rows-at* block) (rows-names parsed))
    block))

(defun rows-for (block)
  (%at *rows-at* block))

(defun passes-of (parsed)
  (let ((v (uniforms-passes parsed)))
    (if (absent-p v)
        '()
        (let ((out '()))
          (dotimes (i (alen v) (nreverse out))
            (push (clstring (aget v i)) out))))))

(defun hold (parsed clock)
  "PARSED is the last frame for its block from now on, and any row in it that
moves is stamped with CLOCK, the moment it arrived by, so WRITE-VALUES can say
how long it has been moving."
  (let* ((names (uniforms-passes parsed))
         (block ((oget names "join") ",")))
    (%stamp block clock)
    (setf (oget parsed "$floats") (uniforms-floats parsed)
          (oget parsed "$base") (oget parsed "$floats")
          (oget parsed "$seq") (uniforms-seq parsed)
          (oget parsed "$ints") (let ((ints (uniforms-ints parsed)))
                                  (if (null ints) nil (%signed ints))))
    (setf (oget *held-at* block) parsed)
    (dotimes (i (alen names) block)
      (setf (oget *reads-at* (aget names i)) block))))

(defun %stamp (block clock)
  (let ((rows (rows-for block)))
    (dotimes (i (if (null rows) 0 (alen rows)))
      (let ((row (aget rows i)))
        (unless (absent-p (oget row "rate"))
          (setf (oget row "at") clock))))))

(defun patch-held (parsed clock)
  (let* ((block ((oget (patch-passes parsed) "join") ","))
         (held (%at *held-at* block)))
    (when (and held (eql (oget held "$seq") (patch-base parsed)))
      (let* ((at (patch-at parsed))
             (floats (patch-floats parsed))
             (out (new #j:Float32Array (oget held "$base")))
             (k 0))
        (dotimes (i (if (absent-p at) 0 (floor (alen at) 2)))
          (let ((from (aget at (* 2 i))))
            (dotimes (j (aget at (+ (* 2 i) 1)))
              (setf (oget out (+ from j)) (aget floats k))
              (setf k (+ k 1)))))
        (%stamp block clock)
        (setf (oget held "$floats") out)))))

(defun %moved (values rates n seconds)
  "VALUES carried SECONDS along at RATES, as a fresh Float32Array of N."
  (let ((out (new #j:Float32Array n)))
    (dotimes (i n out)
      (setf (oget out i) (+ (aget values i) (* (aget rates i) seconds))))))

(defun %slice (array from n)
  ((oget array "subarray") from (+ from n)))

(defun %signed (ints)
  "The int blob as an Int32Array over the same octets.

There is no i32 blob kind on the wire and there does not need to be one:
u32-blob wrote two's complement and a signed view over those bytes is the
negative numbers back, with nothing converted. uniform1iv wants an Int32Array
and refuses the unsigned one."
  (new #j:Int32Array (oget ints "buffer")))

(defun write-values (name pass unit clock)
  "The game's own uniforms for PASS, written into program NAME at CLOCK, and the
next free texture unit.

A ROW WITH A RATE IS WRITTEN WHERE IT HAS GOT TO: its value plus its rate times
the seconds since HOLD stamped it, so a value the game sent once with a speed
keeps moving on this page's clock until the next frame for its block lands.
This is the one place a number is read element by element, for the one row in
a block that asked for it.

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
  (prog1 (%server-values name pass unit clock)
    (%page-values name pass)))

(defun %server-values (name pass unit clock)
  (let* ((block (%at *reads-at* pass))
         (held (and block (%at *held-at* block)))
         (at unit))
    (if (null held)
        at
        (let ((rows (rows-for block))
              (floats (oget held "$floats"))
              (ints (oget held "$ints")))
          (dotimes (i (if (null rows) 0 (alen rows)) at)
            (let* ((row (aget rows i))
                   (which (oget row "name"))
                   (found (%row-type row))
                   (from (oget row "offset"))
                   (n (and found (* (oget row "count") (row-components found)))))
              (cond ((null found) nil)
                    ((null (row-call found))
                     (set-1i name which at)
                     (setf at (+ at 1)))
                    ((row-matrix-p found)
                     (set-matrices name which (row-call found)
                                   (%slice floats from n)))
                    ((absent-p (oget row "rate"))
                     (set-many name which (row-call found)
                               (%slice (if (row-integer-p found) ints floats)
                                       from n)))
                    (t (set-many name which (row-call found)
                                 (%moved (%slice floats from n)
                                         (%slice floats (oget row "rate") n)
                                         n (- clock (oget row "at"))))))))))))
