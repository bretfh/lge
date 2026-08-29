(defpackage #:lge2/client/render
  (:use #:cl #:jscl/ffi)
  (:import-from #:lge2/client/js #:complain #:say #:aget #:alen)
  (:import-from #:lge2/client/asset #:fetching-p)
  (:import-from #:lge2/client/gl #:context #:constant #:constant-named #:use
                #:program-named #:clear #:set-1f #:set-1i #:set-2f #:set-3f
                #:set-4f #:set-mat4)
  (:import-from #:lge2/wire/uniforms #:uniforms-pass)
  (:import-from #:lge2/client/uniforms #:hold #:forget-uniforms #:write-values)
  (:import-from #:lge2/client/state #:blend #:depth-test #:depth-func
                #:depth-mask #:cull #:winding)
  (:import-from #:lge2/client/target #:add-target #:drop-target #:target-named
                #:bind #:bind-colour #:width-of #:height-of)
  (:import-from #:lge2/client/mesh #:add-mesh #:add-mesh-url #:drop-mesh
                #:mesh-named #:draw-mesh #:add-instances #:drop-instances
                #:draw-instanced #:bind-nothing)
  (:import-from #:lge2/client/texture #:add-texture #:drop-texture
                #:bind-texture #:texture-named)
  (:import-from #:lge2/wire/frame #:absent-p)
  (:import-from #:lge2/wire/render #:render-layouts #:render-targets
                #:render-passes)
  (:import-from #:lge2/wire/mesh #:mesh-name #:mesh-layout #:mesh-verts
                #:mesh-indices #:mesh-tris #:mesh-url #:unmesh-name)
  (:import-from #:lge2/wire/view #:view-projection #:view-camera #:view-eye
                #:draws-pass #:draws-mesh #:draws-instances #:draws-layout
                #:draws-data #:draws-key)
  (:documentation "The frame: the declared graph, the tick's draws, and the walk
that turns one into the other.

A PASS RUNS IN THE ORDER IT ARRIVED. lge2/gl/pass sorts by priority and then by
name before it puts the graph on the wire, so the order is decided once, on the
side that can see every pass, and this file never sorts anything. Two images
therefore agree about it and one image agrees with itself twice.

NOTHING IS INHERITED BETWEEN PASSES. Every pass states its whole state -- depth
test, function and write mask, culling, winding, blending -- because a pass that
draws correctly on its own and wrongly after another one ran is the worst kind
of renderer bug: it is not in either pass.

A DRAW NAMING A MESH OR A LAYOUT THIS CLIENT DOES NOT HOLD IS DROPPED WITH A
COMPLAINT THAT NAMES IT. It is never drawn as nothing. A frame with nothing
bound is a black screen with nothing anywhere saying why, and a black screen is
the one failure that says nothing at all about its cause. The complaint is made
once per name and not once per frame, because sixty identical lines a second is
a log nobody reads.

DRAWS ARE KEYED BY PASS AND MESH AND REPLACED, NOT ACCUMULATED. The wire has no
mark for where a tick begins, so a list that only grew would draw the same mesh
once per tick since the page opened. The name of that slot is
LGE2/WIRE/VIEW:DRAWS-KEY and not a concatenation here: lge2/serve/echo names the
same slot to ask whether a client already holds a draw list, and a name spelled
twice can be spelled two ways. A draw goes when its mesh does, hence UNMESH.

ONE TEXTURE UNIT COUNTER IS THREADED THROUGH THREE THINGS AND STARTED ONCE. A
pass hands units out in this order and no other: the game's own sampler-typed
uniforms first, then the other targets bound under their own names, then the
textures the pass declared. Each stage answers the next free unit and the next
one carries on from it. Restarting anywhere in that chain is two things bound to
unit zero and one of them drawing the other's picture, which is the failure
%SAMPLERS was already written to avoid and which a declared sampler uniform
would have reintroduced.

A TARGET'S COLOUR IS OFFERED TO EVERY PASS THAT IS NOT DRAWING INTO IT, under a
sampler named for the target: a target called \"offscreen\" arrives as
u_offscreen. That is how a present or a post-process reads what an earlier pass
wrote, and it is why a pass needs no source of its own on the wire. The target
being drawn into is skipped, because sampling the framebuffer you are writing is
undefined and looks like corruption rather than like a mistake.")
  (:export #:accept-texture #:accept-untexture
           #:accept-graph #:accept-mesh #:accept-unmesh #:accept-view
           #:accept-draws #:accept-uniforms
           #:frame #:graph-p #:layout-named #:forget-all))
(in-package #:lge2/client/render)

(defvar *layouts* '())
(defvar *passes* '())
(defvar *draws* '())
(defvar *projection* nil)
(defvar *camera* nil)
(defvar *eye* nil)
(defvar *clock* 0.0)
(defvar *said* '())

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

(defun %once (key text)
  "Say TEXT the first time KEY goes wrong and never again.

A draw is wrong once and then wrong on every frame after it, and sixty identical
complaints a second buries the one line that mattered under the same line.

LATE IS NOT WRONG, AND NOTHING WAS LATE BEFORE THERE WAS A FETCH. A picture
whose bytes ride HTTP goes up when the fetch lands, so a pass binds one that is
not here YET; while a fetch is outstanding that is a note and KEY is unrecorded."
  (cond ((fetching-p) (say text))
        ((not (member key *said* :test #'string=))
         (setf *said* (cons key *said*))
         (complain text))))

(defun layout-named (name)
  (cdr (assoc name *layouts* :test #'string=)))

(defun graph-p ()
  (and *passes* t))

(defun forget-all ()
  (dolist (entry *draws*) (drop-instances (car entry)))
  (forget-uniforms)
  (setf *layouts* '() *passes* '() *draws* '() *said* '()))

(defun %pass-named (name)
  (dolist (p *passes* nil)
    (when (string= name (clstring (oget p "name"))) (return p))))

(defun %take-layouts (layouts)
  (setf *layouts* '())
  (dotimes (i (alen layouts))
    (let ((l (aget layouts i)))
      (setf *layouts* (cons (cons (clstring (oget l "name")) l) *layouts*)))))

(defun %take-targets (targets canvas-width canvas-height)
  (dolist (name (lge2/client/target:names)) (drop-target name))
  (dotimes (i (alen targets))
    (let ((tg (aget targets i)))
      (add-target (clstring (oget tg "name"))
                  (oget tg "width") (oget tg "height")
                  (clstring (oget tg "colour"))
                  (clbool (oget tg "depth"))
                  (clbool (oget tg "screen"))
                  canvas-width canvas-height))))

(defun %take-passes (passes)
  (let ((out '()))
    (dotimes (i (alen passes))
      (setf out (cons (aget passes i) out)))
    (setf *passes* (reverse out))))

(defun accept-graph (parsed canvas-width canvas-height)
  "The declared render graph, whole: every layout, every target, every pass.

Resent on redefinition, so this replaces rather than adds. Every target is
dropped and rebuilt, because a target that changed size is a target whose
framebuffer is the wrong size and there is nothing to say which ones moved."
  (%take-layouts (render-layouts parsed))
  (%take-targets (render-targets parsed) canvas-width canvas-height)
  (%take-passes (render-passes parsed))
  (setf *said* '())
  (say (concatenate 'string "graph ok: "
                    (clstring (#j:String (length *passes*))) " passes")))

(defun accept-mesh (parsed)
  (let* ((name (mesh-name parsed))
         (which (mesh-layout parsed))
         (layout (layout-named which)))
    (cond ((null layout)
           (complain (concatenate 'string "mesh " name " is written under layout "
                                  which ", which this client does not hold. The "
                                  "render frame carries every layout and has to "
                                  "arrive first; the mesh was dropped rather "
                                  "than uploaded against a guess")))
          ((not (absent-p (mesh-url parsed)))
           (add-mesh-url name layout (mesh-url parsed) (mesh-tris parsed)))
          ((absent-p (mesh-verts parsed))
           (complain (concatenate 'string "mesh " name " arrived with neither "
                                  "vertices nor a url to fetch them from")))
          (t (add-mesh name layout (mesh-verts parsed) (mesh-indices parsed))
             (say (concatenate 'string "mesh ok: " name))))))

(defun accept-unmesh (parsed)
  (let ((name (unmesh-name parsed)))
    (dolist (entry *draws*)
      (when (string= name (second entry))
        (drop-instances (car entry))))
    (setf *draws* (remove name *draws* :key #'second :test #'string=))
    (drop-mesh name)))

(defun accept-texture (parsed)
  "A picture, uploaded and held by name. The frame is handed on whole: the
texture layer reads its own fields, so nothing here has to know what a mip level
or an internal format is."
  (add-texture parsed))

(defun accept-untexture (parsed)
  (drop-texture (clstring (oget parsed "name"))))

(defun accept-view (parsed)
  (setf *projection* (view-projection parsed)
        *camera* (view-camera parsed)
        *eye* (view-eye parsed)))

(defun %keep-draw (key pass name instances)
  (setf *draws* (cons (list key name pass instances)
                      (remove key *draws* :key #'car :test #'string=))))

(defun accept-draws (parsed)
  "One pass's worth of one mesh, with the instance rows to draw it against.

The rows go up here and not in the frame loop, because they change once a tick
and a frame may be drawn more often or less often than a tick arrives.
Re-uploading unchanged rows every frame is the cost the wire was shaped to
avoid.

NOT INSTANCED AND INSTANCED-WITH-NOTHING ARE TWO DIFFERENT DRAWS AND THEY USED
TO BE ONE NUMBER. Both were kept as a count of zero, and %DRAWS-FOR read a zero
as \"draw this mesh once, without instancing\" -- which is exactly right for a
draw list that named no layout at all, the way a world chunk baked in world
space does, and exactly wrong for a draw list that named a layout and then
carried no rows.

WHAT THAT COST WAS LGE2/UI/DRAW:EMPTY-FRAME, whose entire job it defeats. That
function exists because \"the wire has no mark for a pass going away: a client
keyed by pass and mesh goes on drawing the last rows it was given forever. A
menu that was dismissed would stay on the screen.\" It sends instances 0 -- and
zero meant draw once, so dismissing a menu drew the shared unit quad a single
time against whatever instance attributes were last bound. On screen that is one
stray coloured rectangle where the first widget used to be, which survives every
assertion anybody thought to write, because the rows are all correct and there
is simply one draw call too many.

THE LAYOUT IS WHAT TELLS THEM APART, and it is already on the wire. A draw list
that names no instance layout is not instanced; one that names a layout is, and
then the count means what it says. NIL is kept for the first and 0 for the
second, so the two arms of %DRAWS-FOR are reading a distinction the frame
actually carries rather than inferring one from a number that cannot hold it."
  (let* ((pass (draws-pass parsed))
         (name (draws-mesh parsed))
         (count (draws-instances parsed))
         (which (draws-layout parsed))
         (data (draws-data parsed))
         (key (draws-key pass name)))
    (cond ((null (mesh-named name))
           (%once key (concatenate 'string "pass " pass " draws mesh " name
                                   ", which this client does not hold. The "
                                   "draw was dropped rather than drawn as "
                                   "nothing")))
          ;; No layout named: a plain drawElements of the mesh itself. NIL, and
          ;; the count is not consulted -- there are no rows for it to count.
          ((or (absent-p which) (null which))
           (%keep-draw key pass name nil))
          ;; A layout was named, so this is instanced and the count is real.
          ;; Zero rows is a draw list saying draw NOTHING, and it has to be
          ;; kept rather than dropped: the client is holding rows from last
          ;; time and this is the frame that takes them off the screen.
          ((or (null count) (not (plusp count)) (absent-p data))
           (%keep-draw key pass name 0))
          ((null (layout-named which))
           (%once key (concatenate 'string "pass " pass " draws " name
                                   " against instance layout " which
                                   ", which this client does not hold")))
          (t (add-instances key (layout-named which) data)
             (%keep-draw key pass name count)))))

(defun accept-uniforms (parsed)
  "One pass's worth of a game's own uniform values, held until that pass runs.

Held per pass and replaced rather than accumulated, the way a draw list is: the
wire has no mark for where a tick begins. A game that sends a fog colour once
keeps it, because the last frame for a pass is what that pass writes every frame
after it until another arrives.

A FRAME NAMING A PASS THIS CLIENT DOES NOT HOLD, OR ONE WHOSE PROGRAM IT HAS NOT
COMPILED, IS REPORTED ONCE AND DROPPED. Keeping it would write names into
whatever program happened to be bound, where every setter silently drops them,
and the game would watch a value that never moved with nothing anywhere saying
why."
  (let* ((pass (uniforms-pass parsed))
         (p (%pass-named pass)))
    (if (and p (program-named (clstring (oget p "program"))))
        (hold pass parsed)
        (%once (concatenate 'string "uniforms/" pass)
               (concatenate 'string "uniforms arrived for pass " pass
                            ", which this client does not hold, or whose "
                            "program it has not compiled. They were dropped "
                            "rather than written to whatever was bound")))))

(defun %state (p)
  (depth-test (clbool (oget p "depth-test")))
  (depth-func (%enum (clstring (oget p "depth-func"))))
  (depth-mask (clbool (oget p "depth-write")))
  (let ((face (oget p "cull")))
    (cull (if (absent-p face) nil (%enum (clstring face)))))
  (winding (%enum (clstring (oget p "winding"))))
  (let ((pair (oget p "blend")))
    (cond ((absent-p pair) (blend nil))
          (t (blend t)
             ((oget (context) "blendFunc")
              (constant-named (clstring (aget pair 0)))
              (constant-named (clstring (aget pair 1))))))))

(defun %clear (p)
  "Clear what the pass declared, to the colour it declared.

After the state and not before it. A depth clear is subject to the depth write
mask, so clearing depth with writes off does nothing whatever and the frame
keeps the last one's depths."
  (let ((mask (oget p "clear-mask"))
        (colour (oget p "clear")))
    (unless (absent-p mask)
      (let ((bits 0))
        (dotimes (i (alen mask))
          (setf bits (logior bits (constant-named (clstring (aget mask i))))))
        (when (plusp bits)
          (if (absent-p colour)
              (clear 0.0 0.0 0.0 1.0 bits)
              (clear (aget colour 0) (aget colour 1) (aget colour 2)
                     (aget colour 3) bits)))))))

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

(defun %textures (p program unit)
  "The textures this pass declared, on the units after the target samplers.

A pass naming a texture the client does not hold is reported once and skipped.
Leaving the sampler unbound would not fail: it reads unit zero, so the pass
would draw whatever the previous one left there, which looks like a shading bug
a long way from the frame that caused it."
  (let ((bounds (oget p "textures"))
        (at unit))
    (unless (absent-p bounds)
      (dotimes (i (alen bounds) at)
        (let* ((bound (aget bounds i))
               (name (clstring (oget bound "texture")))
               (uniform (clstring (oget bound "uniform"))))
          (if (texture-named name)
              (progn (bind-texture name program uniform at)
                     (setf at (+ at 1)))
              (%once (concatenate 'string "texture " name)
                     (concatenate 'string "a pass binds texture " name
                                  ", which this client does not hold"))))))))

(defun %uniforms (name target-name pass)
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
  (%samplers name target-name (write-values name pass 0)))

(defun %fullscreen ()
  "Three vertices out of gl_VertexID with no buffer bound at all.

Three and not six: one triangle covering the viewport has no seam down the
diagonal and rasterises fewer quads. BIND-NOTHING first, because whichever
vertex array a mesh left bound would otherwise still be, with its attributes
enabled over a buffer this shader never asked for."
  (bind-nothing)
  ((oget (context) "drawArrays") (constant :triangles) 0 3))

(defun %draws-for (pass)
  "Every draw list filed under PASS, drawn.

THREE CASES AND NOT TWO. NIL is a draw list that named no instance layout, which
is a plain mesh drawn once; a positive count is that many instances; and zero is
a draw list that named a layout and carried no rows, which draws NOTHING. See
ACCEPT-DRAWS: the last two used to share the value 0 and the zero arm fell
through to DRAW-MESH, so an empty draw list drew one stray quad instead of
clearing the pass -- which is LGE2/UI/DRAW:EMPTY-FRAME doing the opposite of what
it exists for."
  (dolist (entry (reverse *draws*))
    (when (string= pass (third entry))
      (let ((name (second entry))
            (count (fourth entry)))
        (cond ((null (mesh-named name))
               (%once (car entry)
                      (concatenate 'string "pass " pass " draws mesh " name
                                   ", which this client no longer holds")))
              ((null count) (draw-mesh name))
              ((plusp count) (draw-instanced name (car entry) count))
              (t nil))))))

(defun %pass (p canvas-width canvas-height)
  (let ((name (clstring (oget p "name")))
        (program (clstring (oget p "program")))
        (into (clstring (oget p "target"))))
    (cond ((null (program-named program))
           (%once name (concatenate 'string "pass " name " runs program "
                                    program ", which this client has not "
                                    "compiled. The shaders frame carries it "
                                    "and has to arrive first; the pass was "
                                    "skipped rather than run with nothing "
                                    "bound")))
          ((null (bind into canvas-width canvas-height)) nil)
          (t (%state p)
             (%clear p)
             (use program)
             (%textures p program (%uniforms program into name))
             (if (string= "fullscreen" (clstring (oget p "kind")))
                 (%fullscreen)
                 (%draws-for name))))))

(defun frame (canvas-width canvas-height seconds)
  "One frame: every pass, in the order the graph declared them."
  (setf *clock* (+ *clock* seconds))
  (dolist (p *passes*)
    (%pass p canvas-width canvas-height)))
