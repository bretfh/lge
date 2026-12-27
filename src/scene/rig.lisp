(defpackage #:lisp-graphics/scene/rig
  (:use #:cl #:lisp-graphics/scene/document #:lisp-graphics/scene/play #:lisp-graphics/scene/display)
  (:local-nicknames (#:glb #:lisp-graphics/gl/gltf) (#:skin #:lisp-graphics/gl/skin)
                    (#:pose #:lisp-graphics/wire/pose) (#:sam #:lisp-graphics/gl/sample)
                    (#:anim #:lisp-graphics/scene/animation) (#:motion #:lisp-graphics/gl/motion)
                    (#:rt #:lisp-graphics/app/runtime) (#:resource #:lisp-graphics/resource) (#:view #:lisp-graphics/wire/view))
  (:export #:bind-rig #:paint-weight #:influence #:register-source #:fitted-chain #:transfer-binding #:contact-error #:performance-row #:set-performance #:bake-clip #:clip-source #:clip-settings
           #:rig-source #:named-corrections #:retarget-corrections
           #:rig #:rigs #:load-rig #:rig-info #:rig-of #:find-rig #:rig-kind #:rig-model #:rig-clips #:rig-skeleton
           #:rig-parts #:part #:part-name #:part-index #:part-prim #:part-mesh #:part-material #:find-part
           #:figure-palette #:figure-pose #:shown-pose #:contacts #:beside #:figures #:figures-palette #:split-palette #:rigs-in #:rig-stream #:declare-figures))
(in-package #:lisp-graphics/scene/rig)

(defclass part ()
  ((name :initarg :name :reader part-name) (index :initarg :index :reader part-index)
   (mesh :initarg :mesh :reader part-mesh) (material :initarg :material :reader part-material)
   (prim :initarg :prim :reader part-prim))
  (:documentation "One piece of a model that can be picked. Its name stays the same when the model is packed or reordered."))
(defclass rig ()
  ((kind :initarg :kind :reader rig-kind) (name :initarg :name :reader rig-name) (revision :initarg :revision :reader rig-revision)
   (model :initarg :model :reader rig-model) (parts :initarg :parts :reader rig-parts)
   (skeleton :initarg :skeleton :reader rig-skeleton) (clips :initarg :clips :reader rig-clips) (info :reader rig-data))
  (:documentation "One animated model. Any number of figures in a scene can use it."))
(loop for (name text) in '((part-name "What a part is called, the same in every packing of the model.") (part-index "Its place among the parts of this revision, as shaders count them.")
                          (part-mesh "The mesh in the file it came from.") (part-material "The name of its material.") (part-prim "Its vertices and triangles.")
                          (rig-kind "The node kind that shows this model.") (rig-model "What was read from the file.") (rig-parts "Its parts in the order they are drawn.")
                          (rig-skeleton "The joints every clip moves.") (rig-clips "Its clips in file order."))
      do (setf (documentation name 'function) text))
(defmethod print-object ((rig rig) stream) (print-unreadable-object (rig stream :type t) (princ (rig-name rig) stream)))
(defmethod initialize-instance :after ((rig rig) &key)
  (let ((model (rig-model rig)))
    (setf (slot-value rig 'info)
          (object "kind" (rig-kind rig) "name" (rig-name rig) "revision" (rig-revision rig)
                  "parts" (map 'vector #'part-name (rig-parts rig)) "joints" (glb:model-joints model)
                  "parents" (glb:model-parents model) "clips" (map 'vector #'glb:anim-name (glb:model-anims model))
                  "durations" (map 'vector #'glb:anim-duration (glb:model-anims model))))))

(defun rigs () "The loaded models, first loaded first." *rigs*)
(defun find-rig (kind) "The model that node KIND shows, or NIL." (find kind *rigs* :key #'rig-kind :test #'equal))
(defun rig-info (&optional (kind nil given))
  "Return NIL or the metadata of the model KIND shows, by default the first loaded. It has
the revision, kind, part names, skeleton parents, joint names, clip names and durations
in seconds. Array indices are specific to this revision."
  (let ((rig (if given (find-rig kind) (first *rigs*)))) (when rig (rig-data rig))))
(defgeneric rig-of (figure)
  (:documentation "The model that FIGURE, an actor or a node kind, shows. NIL for anything else.")
  (:method ((actor actor)) (find-rig (actor-kind actor)))
  (:method ((kind string)) (find-rig kind)))
(defun figures (world &optional rig)
  "Return the actors in WORLD that show RIG, or any model, in draw order."
  (remove-if-not (lambda (actor) (let ((mine (rig-of actor))) (and mine (or (null rig) (eq rig mine))))) (world-actors world)))
(defun rigs-in (world) "The models WORLD shows." (remove-if-not (lambda (rig) (some (lambda (actor) (eq rig (rig-of actor))) (world-actors world))) *rigs*))
(defun find-part (rig name) "The part of RIG called NAME, or NIL." (find name (rig-parts rig) :key #'part-name :test #'equal))

(defun channel-keys (channel)
  (let ((width (sam:channel-width channel)) (v (sam:channel-values channel)))
    (loop for t0 across (sam:channel-times channel) for at from 0 by width
          collect (cons t0 (coerce (subseq v at (+ at width)) 'list)))))

(defun rig-clip (anim kind index)
  (let ((name (format nil "~A/~D" kind index)))
    (skin:clip name :skeleton kind
               :duration (glb:anim-duration anim)
               :joints (loop for track across (glb:anim-tracks anim) for joint from 0
                             collect (list joint
                                           :translate (channel-keys (glb:track-translate track))
                                           :rotate (channel-keys (glb:track-rotate track))
                                           :scale (channel-keys (glb:track-scale track)))))
    (skin:clip-named name)))

(defun prim-range (prim start count)
  "The triangles of PRIM from index START, with only the vertices they use."
  (let ((seen (make-hash-table)) (order nil) (indices (make-array count)))
    (dotimes (i count)
      (let ((old (aref (glb:prim-indices prim) (+ start i))))
        (setf (aref indices i) (or (gethash old seen)
                                   (prog1 (setf (gethash old seen) (hash-table-count seen)) (push old order))))))
    (setf order (nreverse order))
    (flet ((taken (data width)
             (when data
               (let ((out (make-array (* width (length order)) :element-type (array-element-type data))))
                 (loop for old in order for at from 0 by width do (replace out data :start1 at :start2 (* width old) :end2 (* width (1+ old))))
                 out))))
      (glb::make-prim :material (glb:prim-material prim) :positions (taken (glb:prim-positions prim) 3) :normals (taken (glb:prim-normals prim) 3)
                      :uvs (taken (glb:prim-uvs prim) 2) :joints (taken (glb:prim-joints prim) 4) :weights (taken (glb:prim-weights prim) 4)
                      :indices indices :count (length order)))))
(defun model-parts (doc model)
  "Name every part. A primitive can list the parts packed into it under extras, each with a
name and its first index and index count. Without that a primitive is one part."
  (let ((parts nil) (prims (glb:model-prims model)) (names (make-hash-table :test 'equal)))
    (flet ((add (name mesh prim)
             (let ((times (incf (gethash name names 0))))
               (push (make-instance 'part :name (if (= times 1) name (format nil "~A (~D)" name times)) :index (length parts)
                                          :mesh mesh :material (glb:prim-material prim) :prim prim)
                     parts))))
      (loop for mesh across (field doc "meshes")
            for name = (field mesh "name" "Mesh")
            do (loop for raw across (field mesh "primitives") for j from 0
                     for prim = (pop prims) for packed = (field (field raw "extras" (object)) "parts")
                     do (if packed
                            (loop for row across packed do (add (field row "name") name (prim-range prim (field row "start") (field row "count"))))
                            (add (if (= 1 (length (field mesh "primitives"))) name (format nil "~A / ~A" name (or (glb:prim-material prim) j))) name prim)))))
    (coerce (nreverse parts) 'vector)))

(defun register-figure (kind clips joints)
  (register-kind kind
    `(("scale" 1 .01 100) ("colour" "#8badcc")
      ("clip" 0 0 ,(1- clips) "integer") ("phase" 0 0 1)
      ("rate" 1 0 8)
      ("moveClip" -1 -1 ,(1- clips) "integer")
      ("speed" 4 .1d0 15)
      ("keys" #() ,clips ,joints "joint-keys")
      ("performance" #() nil nil "performance"))
    :step 'performance-events
    :limit (max 1 (floor 16384 joints))
    :documentation "An animated figure. Frame it with F, choose a clip and use Pose to edit individual joints."
    :field-help '(("clip" . "Choose a source animation. Each clip has its own correction keys.")
                  ("moveClip" . "Choose a movement clip for WASD control. Clip plays at rest. None disables control.")
                  ("speed" . "Travel distance per second when Move clip is set.")
                  ("phase" . "Start position from 0 to 1 along the source clip. The timeline shows seconds.")
                  ("rate" . "Playback multiplier. Use 0 to hold this pose or 1 for source speed.")
                  ("scale" . "Uniform display size. Wrist offsets stay in the model's original units."))))

(defun load-rig (path)
  "Register an LGE rig or an indexed GLB with one skin and animation, and return its node kind.
Load as many as a project needs. Loading the same file again does nothing.
The kind includes the file revision to prevent silent retargeting of saved indices."
  (when (equalp "rig" (pathname-type path))
    (return-from load-rig (register-source (com.inuoe.jzon:parse (uiop:read-file-string path)))))
  (let* ((bytes (glb::%slurp path))
         (hash (lisp-graphics/serve/digest:hash-of bytes))
         (kind (concatenate 'string "Rig-" hash)))
    (unless (find-rig kind)
      (let* ((doc (glb::%chunks bytes)) (model (glb:read-glb path)) (anims (glb:model-anims model)) (joints (glb:model-joints model)))
        (unless (equal hash (lisp-graphics/serve/digest:hash-of (glb::%slurp path)))
          (error "Rig changed during import"))
        (unless (and (= 1 (length (field doc "skins"))) anims (glb:model-prims model)
                     (every (lambda (p) (and (glb:prim-joints p) (glb:prim-weights p)))
                            (glb:model-prims model)))
          (error "Expected indexed meshes with one skin, four weights and animation"))
        (skin:skeleton kind :joints joints :parents (glb:model-parents model) :inverses (glb:model-inverses model))
        (let ((rig (make-instance 'rig :kind kind :name (file-namestring path) :revision hash :model model
                                       :parts (model-parts doc model) :skeleton (skin:skeleton-named kind)
                                       :clips (coerce (loop for anim in anims for i from 0 collect (rig-clip anim kind i)) 'vector))))
          (register-figure kind (length anims) (length joints))
          (setf *rigs* (append *rigs* (list rig)))
          (format t "~&~A ~A / ~D parts, ~D joints, ~D clips~%" path hash (length (rig-parts rig)) (length joints) (length anims)))))
    kind))

(defun find-model (kind)
  (let ((resource (find-if (lambda (resource) (and (eq :mesh (resource:kind resource)) (equal kind (concatenate 'string "Rig-" (resource:revision resource))))) (resource:resources))))
    (when resource (load-rig (resource:file resource)))))
(setf *find-kind* 'find-model)

(defun figure-mesh (rig)
  (let ((data (octets)) (index (make-array 0 :adjustable t :fill-pointer 0)) (base 0))
    (loop for part across (rig-parts rig) for p = (part-prim part) do
      (dotimes (v (glb:prim-count p))
        (dotimes (k 3) (floats data (aref (glb:prim-positions p) (+ (* 3 v) k))))
        (dolist (stream (list (glb:prim-joints p) (glb:prim-weights p)))
          (dotimes (k 4) (floats data (aref stream (+ (* 4 v) k)))))
        (floats data (part-index part)))
      (loop for i across (glb:prim-indices p) do (vector-push-extend (+ base i) index))
      (incf base (glb:prim-count p)))
    (lisp-graphics/gl/mesh:mesh (rig-kind rig) :layout "weighted" :verts (packed data)
                       :indices (copy-seq index) :bounds '(-100 -100 -100 100 100 100))))

(defun rig-stream (rig) "The name one palette for every figure of RIG travels under." (concatenate 'string (rig-kind rig) "/figures"))
(defvar *figures* (make-hash-table :test 'equal))
(rt:register-local '*figures* (lambda (backend symbol) (declare (ignore backend symbol)) (make-hash-table :test 'equal)))
(defun declare-figures (rig count)
  "Declare what COUNT figures of RIG draw with. Return true when the number of them changed."
  (let* ((kind (rig-kind rig)) (stream (rig-stream rig)) (had (gethash kind *figures*)) (rows (* (max 1 count) (skin:joint-count (rig-skeleton rig)))))
    (unless (eql had (max 1 count))
      (lisp-graphics/gl/texture:texture (pose:palette-texture stream) :width pose:+palette-columns+ :height rows
        :levels (list (make-array (* 12 rows) :element-type '(unsigned-byte 8) :initial-element 0))
        :min-filter :nearest :mag-filter :nearest)
      (unless had
        (figure-mesh rig)
        (lisp-graphics/scene/daylight:shaded-pass kind "skin-preview" :priority 2
          :textures (list (cons (pose:palette-texture stream) "u_pose")) :depth-test t :depth-write t :cull nil))
      (setf (gethash kind *figures*) (max 1 count))
      t)))

(defun setup-rig ()
  "Register the skin shader for figures. DECLARE-FIGURES adds each model when a scene shows it."
  (clrhash *figures*)
  (lisp-graphics/gl/layout:deflayout "weighted" (point 3 :f32) (bones 4 :f32) (influence 4 :f32) (part 1 :f32))
  (lisp-graphics/gl/layout:deflayout "figures" (base 3 :f32) (angle 1 :f32) (factor 1 :f32)
                            (tint 3 :f32) (review 3 :f32) (row 1 :f32))
  (lisp-graphics/scene/daylight:lit-program "skin-preview" :uniforms '("u_pose")
    :inputs "layout(location=0) in vec3 point;
layout(location=1) in vec4 bones;
layout(location=2) in vec4 influence;
layout(location=3) in float part;
layout(location=4) in vec3 base;
layout(location=5) in float angle;
layout(location=6) in float factor;
layout(location=7) in vec3 tint;
layout(location=8) in vec3 review;
layout(location=9) in float row;
uniform highp sampler2D u_pose;
"
    :place "vec3 place(){
  vec4 v=vec4(point,1.);
  vec3 p=vec3(0.);
  for(int i=0;i<4;i++) for(int k=0;k<3;k++)
    p[k]+=influence[i]*dot(texelFetch(u_pose,ivec2(k,int(bones[i])+int(row)),0),v);
  float s=sin(angle),c=cos(angle);
  p.xz=mat2(c,-s,s,c)*p.xz;
  return base+p*factor;
}
"
    :cut "  if(review.z>0. && part!=review.x) s=vec4(2.,2.,2.,1.);"
    :vertex "out vec3 p,rgb;
void main(){
  p=place();
  float weight=0.;
  for(int i=0;i<4;i++) if(int(bones[i])==int(review.y)) weight+=influence[i];
  rgb=review.y>=0.?mix(vec3(.14,.2,.38),vec3(1.,.35,.06),weight):
      (part==review.x?vec3(1.,.67,.2):tint);
  gl_Position=u_projection*u_camera*vec4(p,1.);
  if(review.z>0. && part!=review.x) gl_Position=vec4(2.,2.,2.,1.);
}"
    :fragment "in vec3 p,rgb;
out vec4 frag;
void main(){ frag=vec4(daylight(rgb,facetNormal(p),p),1.); }"))

(defmethod lisp-graphics/game/protocol:setup :after ((scene scene-game))
  (let ((world (live-world scene))) (dolist (rig (rigs-in world)) (declare-figures rig (length (figures world rig))))))

(defun clip-of (actor index) (aref (rig-clips (rig-of actor)) index))
(defun corrected-pose (actor clip time &optional (index (property actor "clip")) original)
  (let* ((skeleton (skin:clip-skeleton clip))
         (pose (motion:sample-pose clip time (motion:pose-buffer skeleton)))
         (phase (/ time (skin:duration clip))))
    (unless original
      (maphash (lambda (joint rows)
                 (anim:correct-joint pose (* joint motion:+joint-floats+) rows phase))
               (anim:corrections actor index)))
    pose))

(defun figure-pose (actor &optional original)
  "Sample the editable phase, before instance placement and uniform scale."
  (let* ((clip (clip-of actor (property actor "clip")))
         (time (* (skin:duration clip) (property actor "phase")))
         (skeleton (skin:clip-skeleton clip)))
    (values (if original (motion:sample-pose clip time (motion:pose-buffer skeleton))
                (perform-pose actor nil (corrected-pose actor clip time) nil)) skeleton)))

(defun shown-pose (actor world &optional original)
  "ACTOR's pose at the current time of WORLD, with walking blended in, and its skeleton. ORIGINAL leaves out correction keys."
  (let* ((clip (clip-of actor (property actor "clip"))) (weight (state actor "moveWeight"))
         (idle (lambda () (corrected-pose actor clip (anim:clip-time actor world (skin:duration clip)) (property actor "clip") original))))
    (values
     (perform-pose actor world (if (plusp weight)
         (let* ((index (property actor "moveClip")) (move (clip-of actor index))
                (moving (corrected-pose actor move (anim:move-time actor (skin:duration move)) index original)))
           (if (= weight 1) moving
               (let ((pose (funcall idle)))
                 (loop for offset below (length pose) by motion:+joint-floats+ do (anim:blend-joint pose offset moving offset weight))
                 pose)))
         (funcall idle)) original)
     (skin:clip-skeleton clip))))
(defun figure-palette (actor world &optional original)
  "ACTOR's skin matrices at the current time of WORLD. Pass a true ORIGINAL to skip correction keys, or a
function of ACTOR that answers its matrices. Copy the result before sampling the same clip again."
  (if (functionp original) (funcall original actor)
      (let ((clip (clip-of actor (property actor "clip"))))
        (if (and (zerop (state actor "moveWeight")) (or original (and (zerop (length (property actor "keys"))) (zerop (length (property actor "performance"))))))
            (skin:palette clip (float (anim:clip-time actor world (skin:duration clip)) 1.0))
            (multiple-value-bind (pose skeleton) (shown-pose actor world original) (motion:pose-palette skeleton pose (skin:palette-buffer clip)))))))

(defun joint-named (figure name) (position name (field (rig-data (rig-of figure)) "joints") :test #'equal))
(defun hold (actor &optional seconds)
  "Keep where the joint a Socket follows is, in its figure's own space."
  (declare (ignore seconds))
  (let* ((figure (actor-parent actor)) (joint (and figure (rig-of figure) (joint-named figure (property actor "joint")))))
    (when joint
      (multiple-value-bind (x y z qx qy qz qw) (multiple-value-bind (pose skeleton) (if *world* (shown-pose figure *world*) (figure-pose figure)) (motion:world-joint skeleton pose joint))
        (loop with scale = (property figure "scale") for key in '("heldX" "heldY" "heldZ") for v in (list x y z) do (setf (state actor key) (* scale v)))
        (setf (state actor "heldYaw") (atan (* 2 (+ (* qx qz) (* qw qy))) (- 1 (* 2 (+ (* qx qx) (* qy qy))))) (state actor "held") 1)))))
(defun socket-place (actor)
  (when (zerop (state actor "held")) (hold actor))
  (let ((yaw (state actor "heldYaw")))
    (multiple-value-bind (x z) (lisp-graphics/scene/play::turn (property actor "x") (property actor "z") yaw)
      (values (+ x (state actor "heldX")) (+ (property actor "y") (state actor "heldY")) (+ z (state actor "heldZ")) (+ yaw (* pi (/ (property actor "yaw") 180)))))))
(register-kind "Socket" '(("joint" "" nil nil "text")) :step 'hold :place 'socket-place
  :documentation "Follows a joint of the figure it is under. Put a prop under it to have the figure carry the prop."
  :field-help '(("joint" . "The name of the joint to follow, as the figure's Joint list shows it.")))

(defvar *contacts* (make-hash-table :test 'equal))
(defun contacts (rig clip joint)
  "When the JOINT of RIG rests on the ground in the clip numbered CLIP, as pairs of seconds. Resting is being about as low as the lowest joint and hardly moving."
  (let ((key (list (rig-kind rig) clip joint)))
    (multiple-value-bind (known found) (gethash key *contacts*) (if found known (setf (gethash key *contacts*) (find-contacts rig clip joint))))))
(defun find-contacts (rig clip joint &aux (step 1/30))
  (let* ((source (aref (rig-clips rig) clip)) (skeleton (rig-skeleton rig)) (length (skin:duration source)) (buffer (motion:pose-buffer skeleton)) (from nil) (out nil))
    (labels ((at (time joint) (multiple-value-bind (x y z) (motion:world-joint skeleton (motion:sample-pose source (float time 1f0) buffer) joint) (list x y z)))
             (heights () (loop for each below (skin:joint-count skeleton) collect (second (at 0 each)))))
      (let* ((heights (heights)) (floor (reduce #'min heights)) (size (max 1e-6 (- (reduce #'max heights) floor)))
             (points (loop for time from 0 to length by step collect (cons time (at time joint)))))
        (loop for (here next) on points for (time . point) = here
              for resting = (and next (< (- (second point) floor) (* .1 size)) (< (sqrt (reduce #'+ (mapcar (lambda (a b) (expt (- a b) 2)) (rest next) point))) (* .3 step size)))
              do (cond ((and resting (null from)) (setf from time)) ((and from (not resting)) (push (list from time) out) (setf from nil))))))
    (nreverse out)))
(defun beside (actor kind &optional (gap 5/4))
  "A copy of the figure ACTOR that shows the model KIND, GAP units to its right, in the clip of the same name and at the same moment."
  (let* ((new (find-rig kind)) (old (rig-of actor)) (table (alexandria:copy-hash-table (actor-properties actor))) (names (field (rig-data new) "clips")))
    (flet ((carry (key fallback) (let ((index (property actor key))) (setf (gethash key table) (or (and (>= index 0) (position (aref (field (rig-data old) "clips") index) names :test #'equal)) fallback)))))
      (carry "clip" 0) (carry "moveClip" -1))
    (unless (equalp (field (rig-data old) "joints") (field (rig-data new) "joints")) (setf (gethash "keys" table) #()))
    (incf (gethash "x" table) gap)
    (lisp-graphics/scene/document::make-actor :path (concatenate 'string (actor-path actor) "/beside") :kind kind :parent (actor-parent actor) :properties table :state (actor-state actor))))

(defun figures-palette (rig world &optional original)
  "The skin matrices of every figure of RIG in WORLD, one after another in FIGURES order."
  (let* ((actors (figures world rig)) (size (* 16 (skin:joint-count (rig-skeleton rig))))
         (out (make-array (* size (length actors)) :element-type 'single-float)))
    (loop for actor in actors for at from 0 by size do (replace out (figure-palette actor world original) :start1 at))
    out))
(defun split-palette (rig world palette)
  "Pair each figure's path with its own matrices in PALETTE from FIGURES-PALETTE."
  (loop with size = (* 16 (skin:joint-count (rig-skeleton rig)))
        for actor in (figures world rig) for at from 0 by size
        collect (cons (actor-path actor) (subseq palette at (+ at size)))))

(defun placement (rig world selection review)
  (let ((out (octets)))
    (loop for actor in (figures world rig) for at from 0 by (skin:joint-count (rig-skeleton rig))
          do (anim:emit-placement actor (lambda (&rest row) (apply #'floats out row)))
             (if (equal (actor-path actor) selection)
                 (apply #'floats out (coerce review 'list))
                 (floats out -1 -1 0))
             (floats out at))
    (packed out)))

(defun figure-frames (g rig)
  (let ((world (live-world g)))
    (lisp-graphics/scene/display::shaded-draws (rig-kind rig) (rig-kind rig) :instances (length (figures world rig)) :layout "figures"
                :data (placement rig world (selection g) (review g)))))

(defun rig-source (rig)
  "Describe the bind pose and the four influences per vertex of every named part.
Part-local vertex indices, inverse binds and parents refer to this model revision."
  (let ((model (rig-model rig)))
    (com.inuoe.jzon:parse (com.inuoe.jzon:stringify
    (object "format" "lge/rig/1" "model" (rig-data rig) "tracks" (source-tracks rig)
            "rests" (glb:model-rests model) "inverses" (glb:model-inverses model)
            "parts" (map 'vector
                         (lambda (part)
                           (let ((p (part-prim part)))
                             (object "name" (part-name part) "positions" (glb:prim-positions p)
                                     "indices" (glb:prim-indices p) "joints" (glb:prim-joints p)
                                     "weights" (glb:prim-weights p))))
                         (rig-parts rig)))))))

(defun unique-channel (name names)
  (unless (and (stringp name) (plusp (length name)) (= 1 (count name names :test #'equal)))
    (error "Missing or ambiguous animation channel ~S" name))
  (position name names :test #'equal))

(defun named-corrections (info rows)
  "Describe local angle corrections by clip and joint names, independent of packing order.
INFO is a RIG-INFO record and ROWS the actor's keys property."
  (let ((clips (field info "clips")) (joints (field info "joints")))
    (unless (lisp-graphics/scene/document::valid-keys rows (length clips) (length joints)) (error "Invalid corrections"))
    (object "format" "lge/clip/1" "revision" (field info "revision")
            "keys" (map 'vector
                        (lambda (row)
                          (let ((clip (aref clips (aref row 0))) (joint (aref joints (aref row 1))))
                            (unique-channel clip clips) (unique-channel joint joints)
                            (concatenate 'vector (vector clip joint) (subseq row 2))))
                        rows))))

(defun retarget-corrections (info data &optional (existing #()))
  "Resolve a NAMED-CORRECTIONS record by name onto INFO. Keep unrelated EXISTING keys.
Reject missing or ambiguous names and duplicate or out-of-range keys before replacing anything."
  (let* ((keys (field data "keys")) (clips (field info "clips")) (joints (field info "joints")))
    (unless (and (equal "lge/clip/1" (field data "format")) (vectorp keys) (not (stringp keys)) (<= (length keys) 4096))
      (error "Expected an LGE clip"))
    (let* ((new (map 'vector
                     (lambda (key)
                       (unless (and (vectorp key) (= 6 (length key))) (error "Malformed key"))
                       (let ((clip (unique-channel (aref key 0) clips)) (joint (unique-channel (aref key 1) joints)))
                         (concatenate 'vector (vector clip joint) (subseq key 2))))
                     keys))
           (kept (remove-if (lambda (old)
                              (some (lambda (row) (and (= (aref old 0) (aref row 0)) (= (aref old 1) (aref row 1))
                                                       (< (abs (- (aref old 2) (aref row 2))) .000001)))
                                    new)) existing))
           (all (concatenate 'vector kept new)))
      (unless (lisp-graphics/scene/document::valid-keys all (length clips) (length joints)) (error "Invalid key values or duplicate keys"))
      all)))
