(defpackage #:lge2/scene/rig
  (:use #:cl #:lge2/scene/document #:lge2/scene/play #:lge2/scene/display)
  (:local-nicknames (#:glb #:lge2/gl/gltf) (#:skin #:lge2/gl/skin)
                    (#:pose #:lge2/wire/pose) (#:sam #:lge2/gl/sample)
                    (#:anim #:lge2/scene/animation) (#:motion #:lge2/gl/motion) (#:serve #:lge2/game/serve)
                    (#:sock #:lge2/serve/socket) (#:view #:lge2/wire/view))
  (:export #:load-rig #:rig-info #:figure-palette #:figure-pose #:figures #:rig-data-model))
(in-package #:lge2/scene/rig)

(defstruct rig-data model clips info)
(setf (documentation 'rig-data-model 'function) "Return the registered GLB model used for skinning and triangle picking.")
(defparameter *slots* '("figure-a" "figure-b"))

(defun rig-info ()
  "Return NIL or the active GLB's metadata, including its revision, kind,
primitive labels, skeleton parents, joint names, clip names and durations
in seconds. Array indices are specific to this revision."
  (when *rig* (rig-data-info *rig*)))
(defun figure-p (a) (and *rig* (equal (actor-kind a) (field (rig-info) "kind"))))
(defun figures (world)
  "Return the actors in WORLD that use the registered rig, in draw order."
  (remove-if-not #'figure-p (world-actors world)))

(defun channel-keys (channel)
  (let ((width (sam:channel-width channel)) (v (sam:channel-values channel)))
    (loop for t0 across (sam:channel-times channel) for at from 0 by width
          collect (cons t0 (coerce (subseq v at (+ at width)) 'list)))))

(defun rig-clip (anim index)
  (skin:clip (format nil "source-~D" index) :skeleton (first *slots*)
             :duration (glb:anim-duration anim)
             :joints (loop for track across (glb:anim-tracks anim) for joint from 0
                           collect (list joint
                                         :translate (channel-keys (glb:track-translate track))
                                         :rotate (channel-keys (glb:track-rotate track))
                                         :scale (channel-keys (glb:track-scale track)))))
  (skin:clip-named (format nil "source-~D" index)))

(defun load-rig (path)
  "Register one trusted indexed, single-skin animated GLB before starting a game.
The kind includes the file revision to prevent silent retargeting of saved indices."
  (when (or *rig* (serve:current)) (error "Register one GLB before starting the scene"))
  (let* ((bytes (glb::%slurp path))
         (hash (lge2/serve/digest:hash-of bytes))
         (doc (glb::%chunks bytes))
         (model (glb:read-glb path))
         (kind (concatenate 'string "Rig-" hash))
         (anims (glb:model-anims model))
         (names (loop for mesh across (field doc "meshes") for i from 0
                      append (loop for prim across (field mesh "primitives") for j from 0
                                   collect (format nil "~A / ~D.~D"
                                                   (field mesh "name" "Mesh") i j)))))
    (unless (equal hash (lge2/serve/digest:hash-of (glb::%slurp path)))
      (error "Rig changed during import"))
    (unless (and (= 1 (length (field doc "skins"))) anims names
                 (every (lambda (p) (and (glb:prim-joints p) (glb:prim-weights p)))
                        (glb:model-prims model)))
      (error "Expected indexed meshes with one skin, four weights and animation"))
    (dolist (name *slots*)
      (skin:skeleton name :joints (glb:model-joints model) :parents (glb:model-parents model)
                          :inverses (glb:model-inverses model)))
    (let ((clips (loop for anim in anims for i from 0 collect (rig-clip anim i))))
      (register-kind kind
        `(("scale" 1 .01 100) ("colour" "#8badcc")
          ("clip" 0 0 ,(1- (length clips)) "integer") ("phase" 0 0 1)
          ("rate" 1 0 8)
          ("moveClip" -1 -1 ,(1- (length clips)) "integer")
          ("speed" 4 .1d0 15)
          ("keys" #() ,(length clips) ,(length (glb:model-joints model)) "joint-keys"))
        :limit (length *slots*)
        :documentation "An animated figure. Frame it with F, choose a clip and use Pose to edit individual joints."
        :field-help '(("clip" . "Choose a source animation. Each clip has its own correction keys.")
                      ("moveClip" . "Choose a movement clip for WASD control. Clip plays at rest. None disables control.")
                      ("speed" . "Travel distance per second when Move clip is set.")
                      ("phase" . "Start position from 0 to 1 along the source clip. The timeline shows seconds.")
                      ("rate" . "Playback multiplier. Use 0 to hold this pose or 1 for source speed.")
                      ("scale" . "Uniform display size. Wrist offsets stay in the model's original units.")))
      (setf *rig*
            (make-rig-data :model model :clips (coerce clips 'vector)
              :info (object "kind" kind "name" (file-namestring path) "revision" hash
                            "parts" (coerce names 'vector) "joints" (glb:model-joints model)
                            "parents" (glb:model-parents model)
                            "clips" (map 'vector #'glb:anim-name anims)
                            "durations" (map 'vector #'glb:anim-duration anims)))))
    (format t "~&~A ~A / ~D parts, ~D joints, ~D clips~%" path hash (length names)
            (length (glb:model-joints model)) (length anims))
    kind))

(defun figure-mesh ()
  (let ((data (octets)) (index (make-array 0 :adjustable t :fill-pointer 0)) (base 0))
    (loop for p in (glb:model-prims (rig-data-model *rig*)) for part from 0 do
      (dotimes (v (glb:prim-count p))
        (dotimes (k 3) (floats data (aref (glb:prim-positions p) (+ (* 3 v) k))))
        (dolist (stream (list (glb:prim-joints p) (glb:prim-weights p)))
          (dotimes (k 4) (floats data (aref stream (+ (* 4 v) k)))))
        (floats data part))
      (loop for i across (glb:prim-indices p) do (vector-push-extend (+ base i) index))
      (incf base (glb:prim-count p)))
    (lge2/gl/mesh:mesh "figure" :layout "weighted" :verts (packed data)
                       :indices (copy-seq index) :bounds '(-100 -100 -100 100 100 100))))

(defun setup-rig ()
  "Register the figure mesh, skin shader, palette textures and render passes
during scene setup. LOAD-RIG must already have registered the source GLB."
  (lge2/gl/layout:deflayout "weighted" (point 3 :f32) (bones 4 :f32) (influence 4 :f32) (part 1 :f32))
  (lge2/gl/layout:deflayout "figures" (base 3 :f32) (angle 1 :f32) (factor 1 :f32)
                            (tint 3 :f32) (review 3 :f32))
  (figure-mesh)
  (lge2/gl/program:program "skin-preview" :uniforms '("u_projection" "u_camera" "u_pose")
    :vertex "layout(location=0) in vec3 point;
layout(location=1) in vec4 bones;
layout(location=2) in vec4 influence;
layout(location=3) in float part;
layout(location=4) in vec3 base;
layout(location=5) in float angle;
layout(location=6) in float factor;
layout(location=7) in vec3 tint;
layout(location=8) in vec3 review;
uniform mat4 u_camera,u_projection;
uniform highp sampler2D u_pose;
out vec3 p,rgb;
void main(){
  vec4 v=vec4(point,1.);
  p=vec3(0.);
  float weight=0.;
  for(int i=0;i<4;i++){
    int j=int(bones[i]);
    for(int k=0;k<3;k++)
      p[k]+=influence[i]*dot(texelFetch(u_pose,ivec2(k,j),0),v);
    if(j==int(review.y)) weight+=influence[i];
  }
  float s=sin(angle),c=cos(angle);
  p.xz=mat2(c,-s,s,c)*p.xz;
  p=base+p*factor;
  rgb=review.y>=0.?mix(vec3(.14,.2,.38),vec3(1.,.35,.06),weight):
      (part==review.x?vec3(1.,.67,.2):tint);
  gl_Position=u_projection*u_camera*vec4(p,1.);
  if(review.z>0. && part!=review.x) gl_Position=vec4(2.,2.,2.,1.);
}"
    :fragment "in vec3 p,rgb;
out vec4 frag;
void main(){
 vec3 n=normalize(cross(dFdx(p),dFdy(p)));
 frag=vec4(rgb*(.56+.54*max(0.,dot(n,normalize(vec3(-.5,.8,.4))))),1.);
}")
  (dolist (name *slots*)
    (let ((texture (pose:palette-texture name)) (count (skin:joint-count (skin:skeleton-named name))))
      (lge2/gl/texture:texture texture :width pose:+palette-columns+ :height count
        :levels (list (make-array (* 12 count) :element-type '(unsigned-byte 8) :initial-element 0))
        :min-filter :nearest :mag-filter :nearest)
      (lge2/gl/pass:pass name :target "screen" :program "skin-preview" :priority 2
        :textures (list (cons texture "u_pose")) :depth-test t :depth-write t :cull nil))))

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
  (let* ((clip (aref (rig-data-clips *rig*) (property actor "clip")))
         (time (* (skin:duration clip) (property actor "phase")))
         (skeleton (skin:clip-skeleton clip)))
    (values (if original (motion:sample-pose clip time (motion:pose-buffer skeleton))
                (corrected-pose actor clip time)) skeleton)))

(defun figure-palette (actor world &optional original)
  "Sample ACTOR's skin matrices at the current world time. Phase supplies
the normalized starting point and rate scales elapsed seconds. Pass a true
ORIGINAL to skip correction keys. Copy the result before retaining it
across subsequent samples of the same clip."
  (let* ((clip (aref (rig-data-clips *rig*) (property actor "clip")))
         (duration (skin:duration clip))
         (time (anim:clip-time actor world duration))
         (weight (state actor "moveWeight")))
    (cond
      ((plusp weight)
       (let* ((index (property actor "moveClip"))
              (move (aref (rig-data-clips *rig*) index))
              (at (anim:move-time actor (skin:duration move)))
              (moving (corrected-pose actor move at index original))
              (pose (if (= weight 1) moving
                        (corrected-pose actor clip time (property actor "clip") original))))
         (unless (= weight 1)
           (loop for offset below (length pose) by motion:+joint-floats+
                 do (anim:blend-joint pose offset moving offset weight)))
         (motion:pose-palette (skin:clip-skeleton clip) pose (skin:palette-buffer clip))))
      ((or original (zerop (length (property actor "keys"))))
       (skin:palette clip (float time 1.0)))
      (t (motion:pose-palette (skin:clip-skeleton clip) (corrected-pose actor clip time)
                              (skin:palette-buffer clip))))))

(defun figure-frame (g a slot)
  (let ((out (octets)))
    (when a
      (anim:emit-placement a (lambda (&rest row) (apply #'floats out row)))
      (if (equal (actor-path a) (selection g))
          (apply #'floats out (coerce (review g) 'list))
          (floats out -1 -1 0)))
    (view:draws :pass slot :mesh "figure" :instances (if a 1 0) :layout "figures" :data (packed out))))

(defun rig-frames (g id)
  "Send the current pose and placement of each visible figure. Supply a
client ID to initialize that viewer, or NIL to broadcast a frame."
  (let* ((world (live-world g)) (actors (figures world)))
    (flet ((send (frame key)
             (if id (sock:send-to id frame :key key) (sock:broadcast frame :key key))))
      (loop for slot in *slots* for a = (pop actors)
            for count = (skin:joint-count (skin:skeleton-named slot)) do
        (when id
          (send (skin:skeleton-frame (skin:skeleton-named slot))
                (concatenate 'string "skeleton/" slot)))
        (when a
          (let* ((fixed (lge2/scene/display::fixed-palette g))
                 (palette (if fixed (funcall fixed a) (figure-palette a world (original g)))))
            (when (lge2/scene/display::observer g) (funcall (lge2/scene/display::observer g) g :palette (cons slot palette)))
            (send (lge2/scene/display::observed (pose:pose :skeleton slot :clip "source" :joints count
                                          :palette (pose:pack-palette palette count)) slot)
                  (concatenate 'string "pose/" slot))))
        (send (lge2/scene/display::observed (figure-frame g a slot) slot) (view:draws-key slot "figure"))))))
