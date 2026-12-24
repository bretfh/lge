(defpackage #:lisp-graphics/client/render
  (:use #:cl #:jscl/ffi)
  (:import-from #:lisp-graphics/client/js #:complain #:say #:aget #:alen)
  (:import-from #:lisp-graphics/client/asset #:once #:forget-said #:fetching-p)
  (:import-from #:lisp-graphics/client/loading #:donep)
  (:import-from #:lisp-graphics/client/gl #:context #:constant #:constant-named #:use
                #:program-named #:clear #:set-1f #:set-1i #:set-2f #:set-3f
                #:set-4f #:set-mat4)
  (:import-from #:lisp-graphics/wire/uniforms #:uniforms-block #:uniforms-passes)
  (:import-from #:lisp-graphics/client/uniforms #:hold #:forget-uniforms #:write-values
                #:passes-of #:accept-rows)
  (:import-from #:lisp-graphics/client/view #:*projection* #:*camera* #:*clock* #:compose)
  (:import-from #:lisp-graphics/client/ear #:face-camera)
  (:import-from #:lisp-graphics/client/skin #:advance-poses)
  (:import-from #:lisp-graphics/client/bind #:bind-state #:clear-declared #:bind-textures #:clears-p
                #:index-passes #:pass-named #:bind-uniforms #:draw-fullscreen #:textures-ready-p)
  (:import-from #:lisp-graphics/client/target #:add-target #:drop-target #:target-named #:take-targets
                #:bind #:bind-colour #:width-of #:height-of)
  (:import-from #:lisp-graphics/client/mesh #:add-mesh #:add-mesh-url #:drop-mesh
                #:mesh-named #:visible-p #:*planes* #:draw-mesh #:add-instances
                #:drop-instances #:draw-instanced #:bind-nothing)
  (:import-from #:lisp-graphics/shared/math #:m4mul #:frustum-planes)
  (:import-from #:lisp-graphics/client/texture #:add-texture #:drop-texture
                #:bind-texture #:texture-named)
  (:import-from #:lisp-graphics/wire/frame #:absent-p)
  (:import-from #:lisp-graphics/wire/render #:render-layouts #:render-targets
                #:render-passes)
  (:import-from #:lisp-graphics/wire/mesh #:mesh-name #:mesh-layout #:mesh-verts
                #:mesh-indices #:mesh-tris #:mesh-url #:mesh-bounds
                #:unmesh-name)
  (:import-from #:lisp-graphics/wire/view #:draws-pass #:draws-mesh #:draws-instances #:draws-layout
                #:draws-data #:draws-key)
  (:import-from #:lisp-graphics/client/blend #:keep-rows #:advance #:forget-blends)
  (:documentation "Render the declared graph in server order, sorted by priority and name.
Each pass sets its own depth, culling, winding and blending state.

LISP-GRAPHICS/WIRE/VIEW:DRAWS-KEY identifies a retained slot by pass and mesh.
New rows replace the previous contents. UNMESH removes the slot.
Park draws while their mesh downloads and report unresolved names once.

Assign texture units consecutively to sampler uniforms, other targets
and declared textures. A pass can sample a previous target by its
u_ name. Skip the current target to avoid framebuffer feedback.")
  (:export #:accept-graph #:accept-mesh #:accept-unmesh
           #:accept-draws #:accept-uniforms
           #:frame #:graph-p #:layout-named #:forget-all #:*on-frame* #:keep-draw #:*draw-visible*))
(in-package #:lisp-graphics/client/render)

(defvar *layouts* '())
(defvar *passes* '())
(defvar *draw-visible* nil)
(defvar *draws* '())
(defvar *on-frame* '())
(defun layout-named (name)
  (cdr (assoc name *layouts* :test #'string=)))

(defun graph-p ()
  (and *passes* t))

(defun forget-all ()
  (dolist (entry *draws*) (drop-instances (car entry)))
  (forget-blends)
  (forget-uniforms)
  (forget-said)
  (setf *layouts* '() *passes* (index-passes '()) *draws* '() *parked* '())
  (%reindex-draws))

(defun %take-layouts (layouts)
  (setf *layouts* '())
  (dotimes (i (alen layouts))
    (let ((l (aget layouts i)))
      (setf *layouts* (cons (cons (clstring (oget l "name")) l) *layouts*)))))

(defun %take-passes (passes)
  (let ((out '()))
    (dotimes (i (alen passes))
      (setf out (cons (aget passes i) out)))
    (setf *passes* (index-passes (reverse out)))))

(defun accept-graph (parsed canvas-width canvas-height)
  "The declared render graph, whole: every layout, every target, every pass.

Resent on redefinition, so this replaces rather than adds."
  (%take-layouts (render-layouts parsed))
  (take-targets (render-targets parsed) canvas-width canvas-height)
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
  (setf (oget parsed "$at") ((oget #j:performance "now"))
        *parked* (cons (cons key parsed) (remove key *parked* :key #'car :test #'string=))))

(defun %file-parked ()
  (when *parked*
    (let ((waiting *parked*))
      (setf *parked* '())
      (dolist (entry waiting)
        (let ((parsed (cdr entry)))
          (cond ((mesh-named (draws-mesh parsed)) (accept-draws parsed))
                ((and (not (fetching-p)) (donep) (> (- ((oget #j:performance "now")) (oget parsed "$at")) 3000))
                 (once (car entry)
                       (concatenate 'string "pass " (draws-pass parsed) " draws mesh "
                                    (draws-mesh parsed) ", which this client does "
                                    "not hold and nothing announced is still "
                                    "arriving. The draw was dropped rather than "
                                    "drawn as nothing")))
                (t (setf *parked* (cons entry *parked*)))))))))

(defvar *keyed* (new #j:Object))
(defvar *by-pass* (new #j:Object)
  "Pass name to its draw entries, in draw order. The index onto *DRAWS*.

%DRAWS-FOR ran (REVERSE *DRAWS*) and then STRING= against every entry, once per
pass per frame -- two dozen conses of garbage and a hundred and fifty string
compares a frame to find the same answer as last time. Measured with Chrome's
profiler on the compound, CHAR= and STRING= and the list walk were 19 ms of a
30 ms frame between them. This is rebuilt when a draw list changes, which is
rarely, and read with one property lookup.")

(defun %reindex-draws ()
  "*DRAWS* is newest-first, because %KEEP-DRAW conses onto the front, and the
frame wants oldest-first. Walking it as it is and consing onto each bucket
reverses it exactly once, which is why there is no REVERSE here."
  (let ((table (new #j:Object))
        (keyed (new #j:Object)))
    (dolist (entry *draws*)
      (let* ((pass (third entry))
             (held (oget table pass)))
        (setf (oget table pass)
              (if (eq held #j:undefined) (list entry) (cons entry held))
              (oget keyed (car entry)) entry)))
    (setf *by-pass* table
          *keyed* keyed)))

(defun keep-draw (key pass name instances &optional textures)
  (let ((held (oget *keyed* key))
        (textures (if (or (null textures) (absent-p textures) (zerop (alen textures))) nil textures)))
    (if (and (not (eq held #j:undefined))
             (string= pass (third held))
             (string= name (second held)))
        (progn (setf (fourth held) instances)
               (oset textures held "$textures")
               (let ((keys (oget held "$keys")))
                 (unless (eq keys #j:undefined) (setf (oget keys "count") instances))))
        (let ((entry (list key name pass instances)))
          (oset textures entry "$textures")
          (setf *draws* (cons entry (remove key *draws* :key #'car :test #'string=)))
          (%reindex-draws)))))

(defun accept-draws (parsed)
  "Replace the draw for one pass and mesh. Upload changed instance rows at
arrival so multiple display frames can reuse them. An absent instance
layout selects a plain mesh and stores NIL. With a layout, zero rows
explicitly clear the previous draw. Keep that zero so dismissing a widget
never draws a stray copy of its shared quad."
  (let* ((pass (draws-pass parsed))
         (name (draws-mesh parsed))
         (count (draws-instances parsed))
         (which (draws-layout parsed))
         (data (draws-data parsed))
         (textures (oget parsed "textures"))
         (id (oget parsed "drawId"))
         (key (if (absent-p id) (draws-key pass name) (clstring id))))
    (cond ((not (absent-p (oget parsed "removed")))
           (setf *parked* (remove key *parked* :key #'car :test #'string=)
                 *draws* (remove key *draws* :key #'car :test #'string=))
           (drop-instances key)
           (lisp-graphics/client/blend:forget-rows key)
           (%reindex-draws))
          ((null (mesh-named name))
           (%park-draw key parsed))
          ((or (absent-p which) (null which))
           (keep-draw key pass name nil textures))
          ((or (null count) (not (plusp count)) (absent-p data))
           (keep-draw key pass name 0 textures))
          ((null (layout-named which))
           (once key (concatenate 'string "pass " pass " draws " name
                                   " against instance layout " which
                                   ", which this client does not hold")))
          (t (keep-rows key (layout-named which) count data)
             (add-instances key (layout-named which) data)
             (keep-draw key pass name count textures)))))

(defun accept-uniforms (parsed)
  "Retain the latest uniform values for a block across ticks. Report unknown
passes or missing programs once and skip the update."
  (let* ((names (uniforms-passes parsed))
         (known (and (not (absent-p names))
                     (dotimes (i (alen names) nil)
                       (let ((p (pass-named (aget names i))))
                         (when (and p (program-named (oget p "program"))) (return t)))))))
    (if known
        (hold parsed *clock*)
        (once (concatenate 'string "uniforms/" (uniforms-block (passes-of parsed)))
              (concatenate 'string "uniforms arrived for " (uniforms-block (passes-of parsed))
                           ", which this client does not hold, or whose "
                           "program it has not compiled. They were dropped "
                           "rather than written to whatever was bound")))))

(defun %draw-keys (entry)
  "Cache native keys until KEEP-DRAW replaces the slot on a name change."
  (let ((keys (oget entry "$keys")))
    (when (eq keys #j:undefined)
      (setf keys (new #j:Object)
            (oget keys "count") (fourth entry)
            (oget keys "mesh") (jsstring (second entry))
            (oget keys "instances") (jsstring (car entry))
            (oget entry "$keys") keys))
    keys))

(defun %unit-index (p uniform)
  (let* ((state (lisp-graphics/client/bind::%cached p)) (map (oget state "$unitIndex")))
    (when (eq map #j:undefined)
      (setf map (new #j:Object))
      (let ((i 0))
        (dolist (bound (oget state "TEXTURES"))
          (setf (oget map (cdr bound)) i)
          (incf i)))
      (setf (oget state "$unitIndex") map))
    (let ((found (oget map uniform)))
      (if (eq found #j:undefined) nil found))))

(defun %bind-draw-textures (p textures)
  (let ((gl (context)) (base (oget p "$textureUnit")) (ok t))
    (do ((i 0 (+ i 2))) ((>= i (alen textures)) ok)
      (let* ((name (aget textures i)) (held (texture-named name))
             (index (%unit-index p (aget textures (+ i 1)))))
        (cond ((null held) (setf ok nil))
              ((null index)
               (once name (concatenate 'string "a draw binds " (clstring name) " to "
                                       (clstring (aget textures (+ i 1)))
                                       ", which its pass does not sample")))
              (t ((oget gl "activeTexture") (+ (constant :texture0) base index))
                 ((oget gl "bindTexture") (oget held "target") (oget held "handle"))))))))

(defun %draws-for (p pass program)
  "Draw retained entries for PASS. Cull plain meshes against the camera
frustum. An instance can move beyond the mesh's own bounds, so only its
count determines whether to draw it. A zero count clears the slot.
Evaluate visibility locally each frame because a skipped network update
would leave the previous draw in place."
  (let ((held (oget *by-pass* pass)) (swapped nil))
    (unless (eq held #j:undefined)
      (dolist (entry held)
        (let* ((keys (%draw-keys entry))
               (name (oget keys "mesh"))
               (count (oget keys "count"))
               (mesh (mesh-named name))
               (textures (oget entry "$textures"))
               (bound (cond ((and textures (not (eq textures #j:undefined)))
                             (setf swapped t)
                             (%bind-draw-textures p textures))
                            (swapped
                             (setf swapped nil)
                             (bind-textures p program (oget p "$textureUnit"))
                             t)
                            (t t))))
          (cond ((not bound) nil)
                ((null mesh)
                 (once (car entry)
                        (concatenate 'string "pass " (clstring pass) " draws mesh " (clstring name)
                                     ", which this client no longer holds")))
                ((null count) (when (and (visible-p mesh) (or (null *draw-visible*) (funcall *draw-visible* p entry mesh)))
                                (draw-mesh name)))
                ((plusp count) (draw-instanced (second entry) (car entry) count))
                (t nil)))))))

(defun %anything-p (pass)
  "Stop at the first draw without a JSCL nonlocal exit in every pass."
  (let ((held (oget *by-pass* pass)) (found nil))
    (unless (eq held #j:undefined)
      (do ((tail held (cdr tail))) ((or found (null tail)))
        (let ((count (oget (%draw-keys (car tail)) "count")))
          (setf found (or (null count) (plusp count))))))
    found))

(defun %names (p)
  "Keep native names to avoid repeated joins of Lisp character arrays."
  (let ((held (oget p "$names")))
    (if (eq held #j:undefined)
        (setf (oget p "$names")
              (list (oget p "name") (oget p "program")
                    (clstring (oget p "target"))
                    (string= "fullscreen" (clstring (oget p "kind")))))
        held)))

(defun %pass (p canvas-width canvas-height)
  "Skip texture checks for empty draw passes while preserving clears and
fullscreen passes."
  (destructuring-bind (name program into fullscreen) (%names p)
    (cond ((null (program-named program))
           (once name (concatenate 'string "pass " (clstring name) " runs program "
                                    (clstring program) ", which this client has not "
                                    "compiled. The shaders frame carries it "
                                    "and has to arrive first; the pass was "
                                    "skipped rather than run with nothing "
                                    "bound")))
          ((and (not fullscreen) (not (clears-p p)) (not (%anything-p name))) nil)
          ((not (textures-ready-p p)) nil)
          ((null (bind into canvas-width canvas-height)) nil)
          (t (bind-state p)
             (clear-declared p)
             (use program)
             (let ((unit (bind-uniforms program into name)))
               (oset unit p "$textureUnit")
               (bind-textures p program unit))
             (if fullscreen
                 (draw-fullscreen)
                 (%draws-for p name program))))))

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
  (lisp-graphics/client/trace:span ("advance") (advance))
  (dolist (hook *on-frame*) (funcall hook seconds))
  (when (compose) (face-camera *camera*))
  (lisp-graphics/client/trace:span ("poses") (advance-poses))
  (setf *planes* (if (or (eq *projection* nil) (eq *camera* nil))
                     nil
                     (frustum-planes (m4mul *projection* *camera*))))
  (dolist (p *passes*)
    (lisp-graphics/client/trace:span ((oget p "name")) (%pass p canvas-width canvas-height))))
