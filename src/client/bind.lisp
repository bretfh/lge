(defpackage #:lge2/client/bind
  (:use #:cl #:jscl/ffi)
  (:import-from #:lge2/client/js #:aget #:alen)
  (:import-from #:lge2/client/asset #:once)
  (:import-from #:lge2/wire/frame #:absent-p)
  (:import-from #:lge2/client/gl #:context #:constant #:constant-named #:clear
                #:set-1f #:set-1i #:set-2f #:set-3f #:set-mat4)
  (:import-from #:lge2/client/state #:blend #:depth-test #:depth-func
                #:depth-mask #:cull #:winding)
  (:import-from #:lge2/client/target #:target-named #:bind-colour #:width-of
                #:height-of)
  (:import-from #:lge2/client/texture #:bind-texture #:texture-named)
  (:import-from #:lge2/client/uniforms #:write-values)
  (:import-from #:lge2/client/mesh #:bind-nothing)
  (:import-from #:lge2/client/view #:*projection* #:*camera* #:*eye* #:*clock*)
  (:documentation "What a pass binds before it draws: its state, its clear, its
samplers and its uniforms, in the order a chain of texture units allows.")
  (:export #:bind-state #:clear-declared #:bind-textures #:bind-uniforms
           #:draw-fullscreen #:clears-p #:index-passes #:pass-named #:textures-ready-p))
(in-package #:lge2/client/bind)

(defparameter +enums+
  '(("NEVER" . :never) ("LESS" . :less) ("EQUAL" . :equal)
    ("LEQUAL" . :lequal) ("GREATER" . :greater) ("NOTEQUAL" . :notequal)
    ("GEQUAL" . :gequal) ("ALWAYS" . :always)
    ("BACK" . :back) ("FRONT" . :front) ("FRONT_AND_BACK" . :front-and-back)
    ("CCW" . :ccw) ("CW" . :cw))
  "Every enum a pass can carry, as the wire spells it and as lge2/client/state
wants it.

The wire carries a NAME because a name is something both sides can check;
lge2/client/state caches against a keyword because a keyword is something EQL
can compare. This is the one place the two vocabularies meet. It would be better
if state.lisp took the name, and then this would not exist.")

(defun %enum (text)
  (let ((found (assoc text +enums+ :test #'string=)))
    (if found
        (cdr found)
        (error "a pass names ~a, which is not a state this client knows" text))))

(defun %resolve (p)
  (let ((face (oget p "cull"))
        (pair (oget p "blend"))
        (mask (oget p "clear-mask"))
        (colour (oget p "clear"))
        (bounds (oget p "textures"))
        (bits 0))
    (unless (absent-p mask)
      (dotimes (i (alen mask))
        (setf bits (logior bits (constant-named (clstring (aget mask i)))))))
    (list :depth-test (clbool (oget p "depth-test"))
          :depth-func (%enum (clstring (oget p "depth-func")))
          :depth-write (clbool (oget p "depth-write"))
          :cull (if (absent-p face) nil (%enum (clstring face)))
          :winding (%enum (clstring (oget p "winding")))
          :blend (if (absent-p pair)
                     nil
                     (list (constant-named (clstring (aget pair 0)))
                           (constant-named (clstring (aget pair 1)))))
          :bits bits
          :colour (if (absent-p colour)
                      (list 0.0 0.0 0.0 1.0)
                      (list (aget colour 0) (aget colour 1) (aget colour 2) (aget colour 3)))
          :textures (if (absent-p bounds)
                        '()
                        (let ((out '()))
                          (dotimes (i (alen bounds) (nreverse out))
                            (let ((bound (aget bounds i)))
                              (push (cons (clstring (oget bound "texture"))
                                          (clstring (oget bound "uniform")))
                                    out))))))))

(defun %cached (p)
  (let ((held (oget p "$state")))
    (if (eq held #j:undefined)
        (setf (oget p "$state") (%resolve p))
        held)))

(defun bind-state (p)
  (let ((c (%cached p)))
    (depth-test (getf c :depth-test))
    (depth-func (getf c :depth-func))
    (depth-mask (getf c :depth-write))
    (cull (getf c :cull))
    (winding (getf c :winding))
    (let ((pair (getf c :blend)))
      (cond ((null pair) (blend nil))
            (t (blend t)
               ((oget (context) "blendFunc") (first pair) (second pair)))))))

(defvar *pass-at* (new #j:Object))

(defun index-passes (passes)
  (let ((at (new #j:Object)))
    (dolist (p passes) (setf (oget at (oget p "name")) p))
    (setf *pass-at* at)
    passes))

(defun pass-named (name)
  (let ((found (oget *pass-at* name)))
    (if (eq found #j:undefined) nil found)))

(defun clears-p (p)
  (plusp (getf (%cached p) :bits)))

(defun clear-declared (p)
  "Clear what the pass declared, to the colour it declared.

After the state and not before it. A depth clear is subject to the depth write
mask, so clearing depth with writes off does nothing whatever and the frame
keeps the last one's depths."
  (let* ((c (%cached p))
         (bits (getf c :bits)))
    (when (plusp bits)
      (let ((colour (getf c :colour)))
        (clear (first colour) (second colour) (third colour) (fourth colour) bits)))))

(defun %samplers (name target-name unit)
  "Every other target bound as a sampler named for it, from UNIT on, and the
next free unit.

Takes the unit rather than starting at zero, and answers one rather than
nothing, because it is the middle of a chain: the game's declared sampler
uniforms come before it and the pass's own textures after, and any of the three
starting again at zero is one of them drawing another's picture."
  (let ((at unit))
    (dolist (other (lge2/client/target:names) at)
      (unless (string= other target-name)
        (when (bind-colour other at)
          (set-1i name (concatenate 'string "u_" other) at)
          (setf at (+ at 1)))))))

(defun textures-ready-p (p)
  "Do not draw until every declared sampler has its uploaded texture.
An asynchronous upload can otherwise leave a sampler on unit zero, reading a
previous pass's render target while that same target is being written."
  (every (lambda (bound) (texture-named (car bound)))
         (getf (%cached p) :textures)))

(defun bind-textures (p program unit)
  "The textures this pass declared, on the units after the target samplers.

A pass naming a texture the client does not hold is reported once and skipped.
Leaving the sampler unbound would not fail: it reads unit zero, so the pass
would draw whatever the previous one left there, which looks like a shading bug
a long way from the frame that caused it."
  (let ((at unit))
    (dolist (bound (getf (%cached p) :textures) at)
      (let ((name (car bound)))
        (if (texture-named name)
            (progn (bind-texture name program (cdr bound) at)
                   (setf at (+ at 1)))
            (once (concatenate 'string "texture " name)
                  (concatenate 'string "a pass binds texture " name
                               ", which this client does not hold")))))))

(defun bind-uniforms (name target-name pass)
  "Everything the engine knows how to say and everything the game does, written
to whichever of them the program declared, and the next free texture unit.

Writing all of them costs nothing a program did not ask for: a uniform the
program never declared has no cached location and the setter drops it. That is
what makes this list the engine's vocabulary rather than a per-game
configuration -- and the game's own values come after it, so a game may not
quietly redefine u_time.

THE UNIT COUNTER STARTS HERE, at zero, and is handed on rather than restarted.
WRITE-VALUES takes it first because a sampler a game declared is written before
anything else is bound, %SAMPLERS carries on from what it answers, and %TEXTURES
from what that answers."
  (unless (eq *projection* nil) (set-mat4 name "u_projection" *projection*))
  (unless (eq *camera* nil) (set-mat4 name "u_camera" *camera*))
  (unless (eq *eye* nil)
    (set-3f name "u_eye" (aget *eye* 0) (aget *eye* 1) (aget *eye* 2)))
  (let ((tg (target-named target-name)))
    (when tg (set-2f name "u_resolution" (width-of tg) (height-of tg))))
  (set-1f name "u_time" *clock*)
  (%samplers name target-name (write-values name pass 0 *clock*)))

(defun draw-fullscreen ()
  "Three vertices out of gl_VertexID with no buffer bound at all.

Three and not six: one triangle covering the viewport has no seam down the
diagonal and rasterises fewer quads. BIND-NOTHING first, because whichever
vertex array a mesh left bound would otherwise still be, with its attributes
enabled over a buffer this shader never asked for."
  (bind-nothing)
  ((oget (context) "drawArrays") (constant :triangles) 0 3))

