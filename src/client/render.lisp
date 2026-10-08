(defpackage #:lge2/client/render
  (:use #:cl #:jscl/ffi)
  (:import-from #:lge2/client/js #:complain #:say #:aget #:alen)
  (:import-from #:lge2/client/asset #:once #:forget-said #:fetching-p)
  (:import-from #:lge2/client/loading #:donep)
  (:import-from #:lge2/client/gl #:context #:constant #:constant-named #:use
                #:program-named #:clear #:set-1f #:set-1i #:set-2f #:set-3f
                #:set-4f #:set-mat4)
  (:import-from #:lge2/wire/uniforms #:uniforms-block)
  (:import-from #:lge2/client/uniforms #:hold #:forget-uniforms #:write-values
                #:passes-of #:accept-rows)
  (:import-from #:lge2/client/view #:*projection* #:*camera* #:*clock* #:compose)
  (:import-from #:lge2/client/ear #:face-camera)
  (:import-from #:lge2/client/skin #:advance-poses)
  (:import-from #:lge2/client/bind #:bind-state #:clear-declared #:bind-textures
                #:bind-uniforms #:draw-fullscreen)
  (:import-from #:lge2/client/target #:add-target #:drop-target #:target-named
                #:bind #:bind-colour #:width-of #:height-of)
  (:import-from #:lge2/client/mesh #:add-mesh #:add-mesh-url #:drop-mesh
                #:mesh-named #:mesh-box #:draw-mesh #:add-instances
                #:drop-instances #:draw-instanced #:bind-nothing)
  (:import-from #:lge2/shared/math #:m4mul #:frustum-planes #:aabb-visible-p)
  (:import-from #:lge2/client/texture #:add-texture #:drop-texture
                #:bind-texture #:texture-named)
  (:import-from #:lge2/wire/frame #:absent-p)
  (:import-from #:lge2/wire/render #:render-layouts #:render-targets
                #:render-passes)
  (:import-from #:lge2/wire/mesh #:mesh-name #:mesh-layout #:mesh-verts
                #:mesh-indices #:mesh-tris #:mesh-url #:mesh-bounds
                #:unmesh-name)
  (:import-from #:lge2/wire/view #:draws-pass #:draws-mesh #:draws-instances #:draws-layout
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
           #:accept-graph #:accept-mesh #:accept-unmesh
           #:accept-draws #:accept-uniforms #:accept-uniform-rows
           #:frame #:graph-p #:layout-named #:forget-all))
(in-package #:lge2/client/render)

(defvar *layouts* '())
(defvar *passes* '())
(defvar *draws* '())
(defun layout-named (name)
  (cdr (assoc name *layouts* :test #'string=)))

(defun graph-p ()
  (and *passes* t))

(defun forget-all ()
  (dolist (entry *draws*) (drop-instances (car entry)))
  (forget-uniforms)
  (forget-said)
  (setf *layouts* '() *passes* '() *draws* '() *parked* '())
  (%reindex-draws))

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
  (forget-said)
  (say (concatenate 'string "graph ok: "
                    (clstring (#j:String (length *passes*))) " passes")))

(defun %box (parsed)
  "The six bounds floats a mesh frame carried, or NIL if it carried none."
  (let ((box (mesh-bounds parsed)))
    (if (or (absent-p box) (null box) (< (alen box) 6)) nil box)))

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
           (add-mesh-url name layout (mesh-url parsed) (mesh-tris parsed)
                         (%box parsed)))
          ((absent-p (mesh-verts parsed))
           (complain (concatenate 'string "mesh " name " arrived with neither "
                                  "vertices nor a url to fetch them from")))
          (t (add-mesh name layout (mesh-verts parsed) (mesh-indices parsed)
                       (%box parsed))
             (say (concatenate 'string "mesh ok: " name))))))

(defun accept-unmesh (parsed)
  (let ((name (unmesh-name parsed)))
    (dolist (entry *draws*)
      (when (string= name (second entry))
        (drop-instances (car entry))))
    (setf *draws* (remove name *draws* :key #'second :test #'string=)
          *parked* (remove name *parked* :test #'string=
                                         :key (lambda (e) (draws-mesh (cdr e)))))
    (%reindex-draws)
    (drop-mesh name)))

(defun accept-texture (parsed)
  "A picture, uploaded and held by name. The frame is handed on whole: the
texture layer reads its own fields, so nothing here has to know what a mip level
or an internal format is."
  (add-texture parsed))

(defun accept-untexture (parsed)
  (drop-texture (clstring (oget parsed "name"))))

(defvar *parked* '()
  "Draw lists whose mesh has not landed yet, by key, newest replacing older.

PARKED AND NOT DROPPED. A draw list is sent in the same breath as the mesh it
names, and the mesh is a URL whose bytes land seconds later; keyed, the list
never comes again, so a client that dropped it drew nothing for that chunk until
the game re-forced its whole draw list on a heartbeat, for everyone, forever.
Held here instead and filed on the frame the mesh is there, it needs no
heartbeat at all. One that is still parked once everything announced has
settled names a mesh nobody declared, and is said once and let go.")

(defun %park-draw (key parsed)
  (setf *parked* (cons (cons key parsed)
                       (remove key *parked* :key #'car :test #'string=))))

(defun %file-parked ()
  (when *parked*
    (let ((waiting *parked*))
      (setf *parked* '())
      (dolist (entry waiting)
        (let ((parsed (cdr entry)))
          (cond ((mesh-named (draws-mesh parsed)) (accept-draws parsed))
                ((and (not (fetching-p)) (donep))
                 (once (car entry)
                       (concatenate 'string "pass " (draws-pass parsed) " draws mesh "
                                    (draws-mesh parsed) ", which this client does "
                                    "not hold and nothing announced is still "
                                    "arriving. The draw was dropped rather than "
                                    "drawn as nothing")))
                (t (setf *parked* (cons entry *parked*)))))))))

(defvar *by-pass* (new #j:Object)
  "Pass name to its draw entries, in draw order. The index onto *DRAWS*.

%DRAWS-FOR ran (REVERSE *DRAWS*) and then STRING= against every entry, once per
pass per frame -- two dozen conses of garbage and a hundred and fifty string
compares a frame to find the same answer as last time. Measured with Chrome's
profiler on the compound, CHAR= and STRING= and the list walk were 19 ms of a
30 ms frame between them. This is rebuilt when a draw list changes, which is
rarely, and read with one property lookup.")

(defun %reindex-draws ()
  ;; *DRAWS* is newest-first, because %KEEP-DRAW conses onto the front, and the
  ;; frame wants oldest-first. Walking it as it is and consing onto each bucket
  ;; reverses it exactly once, which is why there is no REVERSE here.
  (let ((table (new #j:Object)))
    (dolist (entry *draws*)
      (let* ((pass (third entry))
             (held (oget table pass)))
        (setf (oget table pass)
              (if (eq held #j:undefined) (list entry) (cons entry held)))))
    (setf *by-pass* table)))

(defun %keep-draw (key pass name instances)
  (setf *draws* (cons (list key name pass instances)
                      (remove key *draws* :key #'car :test #'string=)))
  (%reindex-draws))

(defun accept-draws (parsed)
  "One pass's worth of one mesh, with the instance rows to draw it against.

NO LAYOUT NAMED IS A PLAIN drawElements OF THE MESH ITSELF: NIL, and the count
is not consulted, because there are no rows for it to count. A layout named is
instanced and the count is real; zero rows is a draw list saying draw NOTHING,
and it has to be kept rather than dropped, because the client is holding rows
from last time and this is the frame that takes them off the screen.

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
           (%park-draw key parsed))
          ((or (absent-p which) (null which))
           (%keep-draw key pass name nil))
          ((or (null count) (not (plusp count)) (absent-p data))
           (%keep-draw key pass name 0))
          ((null (layout-named which))
           (once key (concatenate 'string "pass " pass " draws " name
                                   " against instance layout " which
                                   ", which this client does not hold")))
          (t (add-instances key (layout-named which) data)
             (%keep-draw key pass name count)))))

(defun accept-uniform-rows (parsed)
  "The row table for one block. It arrives on its own key, so it is sent once
and not on every tick; see LGE2/WIRE/UNIFORMS:ROWS-KEY."
  (accept-rows parsed))

(defun accept-uniforms (parsed)
  "One object's worth of a game's own uniform values, held for every pass that reads it.

Held per pass and replaced rather than accumulated, the way a draw list is: the
wire has no mark for where a tick begins. A game that sends a fog colour once
keeps it, because the last frame for a pass is what that pass writes every frame
after it until another arrives.

A FRAME NAMING A PASS THIS CLIENT DOES NOT HOLD, OR ONE WHOSE PROGRAM IT HAS NOT
COMPILED, IS REPORTED ONCE AND DROPPED. Keeping it would write names into
whatever program happened to be bound, where every setter silently drops them,
and the game would watch a value that never moved with nothing anywhere saying
why."
  (let* ((passes (passes-of parsed))
         (known (remove-if-not
                 (lambda (pass)
                   (let ((p (%pass-named pass)))
                     (and p (program-named (clstring (oget p "program"))) t)))
                 passes)))
    (if known
        (hold parsed *clock*)
        (once (concatenate 'string "uniforms/" (uniforms-block passes))
              (concatenate 'string "uniforms arrived for " (uniforms-block passes)
                           ", which this client does not hold, or whose "
                           "program it has not compiled. They were dropped "
                           "rather than written to whatever was bound")))))

(defvar *planes* nil
  "This frame's six clipping planes, or NIL when there is no camera yet.")

(defun %visible-p (mesh)
  "Whether MESH's own box might be inside this frame's frustum.

TRUE WHENEVER THERE IS NOTHING TO GO ON, which is every case that is not a plain
world-space mesh under a camera: no planes yet, or a mesh declared without a
box. A cull that guesses is a hole in the picture, and a hole is worse than the
draw it saved.

INSTANCED DRAWS ARE NOT ASKED. An instance layout puts the mesh somewhere its
own box does not describe -- the shared unit quad is at the origin and its rows
are all over the screen -- so testing those would cull the creature the moment it
walked away from nought. See %DRAWS-FOR, which asks only for the other arm."
  (let ((box (mesh-box mesh)))
    (or (null *planes*)
        (null box)
        (aabb-visible-p *planes*
                        (aget box 0) (aget box 1) (aget box 2)
                        (aget box 3) (aget box 4) (aget box 5)))))

(defun %draws-for (pass)
  "Every draw list filed under PASS that this frame can see, drawn.

THREE CASES AND NOT TWO. NIL is a draw list that named no instance layout, which
is a plain mesh drawn once; a positive count is that many instances; and zero is
a draw list that named a layout and carried no rows, which draws NOTHING. See
ACCEPT-DRAWS: the last two used to share the value 0 and the zero arm fell
through to DRAW-MESH, so an empty draw list drew one stray quad instead of
clearing the pass -- which is LGE2/UI/DRAW:EMPTY-FRAME doing the opposite of what
it exists for.

AND THE FIRST OF THE THREE IS CULLED. LGE2/GL/MESH has refused to declare a mesh
without a box since it was written, LGE2/WIRE/MESH has carried that box across,
and LGE2/SHARED/MATH has had FRUSTUM-PLANES and AABB-VISIBLE-P the whole time
with nothing anywhere calling either -- so a game that had walked past a building
went on drawing its interiors through the back of it forever. Measured on
horror's compound at the spawn: fourteen chunks and 311,519 triangles resident,
of which between 45 and 100 per cent are in front of the camera depending on
which way it is facing.

AABB-VISIBLE-P's own docstring argues this belongs on the server, and the
argument is about a wire and not about this loop: a draw list is keyed by pass
and mesh and a keyed frame that is not sent leaves the client drawing the last
one it got, so there is no way for a server to say NOT THIS FRAME without a mark
the wire does not have. What it costs here is six planes against one corner for
each of a dozen boxes, which is three orders of magnitude under the per-frame
cost this client was measured carrying elsewhere."
  (let ((held (oget *by-pass* pass)))
    (unless (eq held #j:undefined)
      (dolist (entry held)
        (let* ((name (second entry))
               (count (fourth entry))
               (mesh (mesh-named name)))
          (cond ((null mesh)
                 (once (car entry)
                        (concatenate 'string "pass " pass " draws mesh " name
                                     ", which this client no longer holds")))
                ((null count) (when (%visible-p mesh) (draw-mesh name)))
                ((plusp count) (draw-instanced name (car entry) count))
                (t nil)))))))

(defun %pass (p canvas-width canvas-height)
  (let ((name (clstring (oget p "name")))
        (program (clstring (oget p "program")))
        (into (clstring (oget p "target"))))
    (cond ((null (program-named program))
           (once name (concatenate 'string "pass " name " runs program "
                                    program ", which this client has not "
                                    "compiled. The shaders frame carries it "
                                    "and has to arrive first; the pass was "
                                    "skipped rather than run with nothing "
                                    "bound")))
          ((null (bind into canvas-width canvas-height)) nil)
          (t (bind-state p)
             (clear-declared p)
             (use program)
             (bind-textures p program (bind-uniforms program into name))
             (if (string= "fullscreen" (clstring (oget p "kind")))
                 (draw-fullscreen)
                 (%draws-for name))))))

(defun frame (canvas-width canvas-height seconds)
  "One frame: every pass, in the order the graph declared them.

THE FRUSTUM IS BUILT ONCE HERE AND NOT PER PASS. Every pass in a graph draws
through the same camera -- the client writes one projection and one camera into
all of them, from the last view frame -- so six planes a frame is the whole cost
of the cull in %DRAWS-FOR. A game whose passes genuinely see from different
places writes its own matrices as uniforms, which this cannot know about and
which is why a mesh with no box is never culled."
  (setf *clock* (+ *clock* seconds))
  (%file-parked)
  (when (compose) (face-camera *camera*))
  (advance-poses)
  (setf *planes* (if (or (eq *projection* nil) (eq *camera* nil))
                     nil
                     (frustum-planes (m4mul *projection* *camera*))))
  (dolist (p *passes*)
    (%pass p canvas-width canvas-height)))
