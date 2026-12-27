(in-package #:lisp-graphics/studio/native)

(defparameter *camera-source*
  "#version 450
layout(set=1,binding=0) uniform Camera { mat4 view; mat4 projection; };
layout(location=0) out vec3 p;
layout(location=1) out vec3 rgb;
layout(location=2) out vec3 local;
layout(location=3) flat out float tag;
void projectPoint(){
  gl_Position=projection*view*vec4(p,1.);
  gl_Position.z=.5*(gl_Position.w+gl_Position.z);
}
")
(defparameter *block-source*
  "layout(location=0) in vec3 point;
layout(location=1) in vec3 base;
layout(location=2) in vec3 extent;
layout(location=3) in float angle;
layout(location=4) in vec3 tint;
layout(location=5) in float mark;
void main(){
  float c=cos(angle), s=sin(angle);
  p=point*extent;
  p.xz=mat2(c,-s,s,c)*p.xz;
  p+=base; rgb=tint; tag=mark; local=point;
  projectPoint();
}")
(defparameter *face-source*
  "layout(location=0) in vec3 point;
layout(location=1) in vec3 tint;
layout(location=2) in float mark;
void main(){p=point; rgb=tint; tag=mark; local=vec3(0); projectPoint();}")
(defparameter *shade-source*
  "#version 450
layout(location=0) in vec3 p;
layout(location=1) in vec3 rgb;
layout(location=2) in vec3 local;
layout(location=3) flat in float tag;
layout(location=0) out vec4 frag;
void main(){
  vec3 n=normalize(cross(dFdy(p),dFdx(p)));
  vec3 col=rgb*(.73+.36*dot(n,normalize(vec3(-.45,.85,.35))));
  if(tag<0.){
    vec2 lines=abs(fract(p.xz-.5)-.5)/max(fwidth(p.xz),vec2(.0001));
    col=mix(rgb,vec3(.37,.46,.55),.44*(1.-min(min(lines.x,lines.y),1.)));
    if(abs(p.z)<.019) col=vec3(.61,.29,.34);
    if(abs(p.x)<.019) col=vec3(.23,.51,.65);
    col=mix(col,vec3(.093,.112,.15),smoothstep(10.,35.,length(p.xz)));
  }else if(tag>0.){
    vec3 d=(.5-abs(local))/max(fwidth(local),vec3(.0001));
    float edge=min(max(d.x,d.y),min(max(d.x,d.z),max(d.y,d.z)));
    col=mix(col,vec3(.52,.76,1.),tag>1.?.22:1.-smoothstep(.65,1.8,edge));
  }
  frag=vec4(col,1.);
}")
(defparameter *picture-vertex*
  "layout(location=0) in vec3 point;
layout(location=1) in vec2 uv;
layout(location=2) in vec3 tint;
layout(location=3) in float mark;
layout(location=4) in float layer;
void main(){p=point; rgb=tint; tag=mark; local=vec3(uv,layer); projectPoint();}")
(defparameter *picture-shade*
  "#version 450
layout(set=2,binding=0) uniform sampler2DArray pictures;
layout(location=0) in vec3 p;
layout(location=1) in vec3 rgb;
layout(location=2) in vec3 local;
layout(location=3) flat in float tag;
layout(location=0) out vec4 frag;
void main(){
  vec4 c=texture(pictures,vec3(fract(local.xy),local.z));
  if(c.a<.5) discard;
  vec3 n=normalize(cross(dFdy(p),dFdx(p)));
  frag=vec4(mix(c.rgb*rgb,vec3(.52,.76,1.),tag*.4)*(.73+.36*dot(n,normalize(vec3(-.45,.85,.35)))),1.);
}")
(defparameter *corners*
  (loop for i below 8 append (loop for j below 3 collect (if (logbitp j i) .5 -.5))))
(defparameter *indices*
  (loop for axis below 3 append
    (loop for base in (list 0 (ash 1 axis))
          for b = (+ base (ash 1 (mod (1+ axis) 3)))
          for c = (+ base (ash 1 (mod (+ 2 axis) 3)))
          append (list base b c b (+ b c (- base)) c))))
(defun view-camera ()
  (if (running) (geo:scene-camera (s:live-world *game*) (s:camera *game*)) (s:camera *game*)))
(defun matrices (desk aspect)
  (let ((data (make-array 32 :element-type 'single-float)))
    (multiple-value-bind (view proj)
        (if (eq :walk (desk-page desk))
            (destructuring-bind (x y z yaw pitch) (coerce (desk-walk desk) 'list)
              (values (math:m4look-at (math:v3 x y z)
                                     (math:v3 (+ x (sin yaw)) (+ y (tan pitch)) (- z (cos yaw)))
                                     (math:v3 0 1 0))
                      (math:m4perspective 1.1 aspect .05 400)))
            (geo:view-matrices (view-camera)))
      (map-into data (lambda (v) (float v 1f0)) view)
      (dotimes (i 16) (setf (aref data (+ 16 i)) (float (aref proj i) 1f0)))
      (unless (eq :walk (desk-page desk)) (setf (aref data 21) (float (* aspect (aref data 16)) 1f0)))
      data)))
(defun stream-data () (make-array 256 :element-type 'single-float :adjustable t :fill-pointer 0))
(defun emit-values (stream &rest values)
  (dolist (v values) (vector-push-extend (float v 1f0) stream)))
(defun skin (prim palette actor stream indices part)
  "Skin the indexed source in world space so Walk and the editor share one mesh."
  (let* ((points (glb:prim-positions prim)) (joints (glb:prim-joints prim))
         (weights (glb:prim-weights prim)) (start (/ (length stream) 7))
         (scale (property actor "scale")) (review (s:review *game*))
         (tint (property actor "colour")) (marked (= part (aref review 0))))
    (multiple-value-bind (x y z angle) (position-of actor)
      (let ((c (* scale (cos angle))) (s (* scale (sin angle))))
        (loop for i below (length points) by 3 for j from 0 by 4 do
          (let ((u 0.) (v 0.) (w 0.) (strength 0.))
            (dotimes (q 4)
              (let* ((weight (aref weights (+ j q))) (joint (aref joints (+ j q))) (offset (* 16 joint)))
                (when (= joint (aref review 1)) (incf strength weight))
                (flet ((component (axis)
                         (let ((k (+ axis offset)))
                           (* weight (+ (aref palette (+ k 12))
                                        (* (aref palette k) (aref points i))
                                        (* (aref palette (+ k 4)) (aref points (+ i 1)))
                                        (* (aref palette (+ k 8)) (aref points (+ i 2))))))))
                  (when (plusp weight)
                    (incf u (component 0)) (incf v (component 1)) (incf w (component 2))))))
            (emit-values stream (+ x (* c u) (* s w)) (+ y (* scale v)) (+ z (* (- s) u) (* c w)))
            (if (minusp (aref review 1))
                (emit-values stream (geo::channel tint 1) (geo::channel tint 3) (geo::channel tint 5))
                (emit-values stream strength .35 (- 1 strength)))
            (emit-values stream (if marked 2 0))))))
    (loop for index across (glb:prim-indices prim) do (vector-push-extend (+ start index) indices))))
(defun geometry ()
  (let ((world (s:live-world *game*)) (selected (s:selection *game*)) (pictures (stream-data))
        (blocks (stream-data)) (faces (stream-data)) (points nil)
        (indices (make-array 256 :element-type '(unsigned-byte 32) :adjustable t :fill-pointer 0)))
    (geo:emit-blocks (pic:plain-shapes world) selected (lambda (&rest row) (apply #'emit-values blocks row)))
    (geo:emit-surfaces world selected
       (lambda (x y z &optional mark)
         (if mark
             (progn
               (dolist (point (nreverse points))
                 (vector-push-extend (/ (length faces) 7) indices)
                 (apply #'emit-values faces point) (emit-values faces x y z (* 2 mark)))
               (setf points nil))
             (push (list x y z) points))))
    (dolist (actor (rig:figures world))
      (let ((palette (rig:figure-palette actor world (s:original *game*))) (review (s:review *game*)))
        (loop for part across (rig:rig-parts (rig:rig-of actor)) for i = (rig:part-index part)
              when (or (zerop (aref review 2)) (= i (aref review 0)))
              do (skin (rig:part-prim part) palette actor faces indices i))))
    (pic:emit-pictures world selected
                       (lambda (&rest row)
                         (dotimes (i 3) (apply #'emit-values pictures (append (subseq row (* 3 i) (+ 3 (* 3 i))) (subseq row (+ 9 (* 2 i)) (+ 11 (* 2 i))) (nthcdr 15 row))))))
    (list blocks faces indices pictures (and (plusp (length pictures)) (pic:atlas-for world)))))
(defun release-scene (app)
  (let ((desk (desk app)) (d (win:device app)))
    (release-walk desk d)
    (dolist (mesh (desk-meshes desk)) (gpu:release-mesh d mesh))
    (dolist (pipeline (list (desk-blocks desk) (desk-faces desk) (desk-pictures desk)))
      (when pipeline (gpu:release-pipeline d pipeline)))
    (when (desk-sampler desk) (gpu:free-sampler d (shiftf (desk-sampler desk) nil)))
    (when (desk-atlas desk) (gpu:release-texture d (rest (shiftf (desk-atlas desk) nil))))
    (setf (desk-pictures desk) nil)
    (setf (desk-blocks desk) nil (desk-faces desk) nil (desk-meshes desk) nil (desk-last-data desk) nil)))
(defun picture-mesh (desk d cmd vertices atlas)
  (unless (desk-pictures desk)
    (setf (desk-pictures desk) (gpu:build-pipeline d (concatenate 'string *camera-source* *picture-vertex*) *picture-shade* '(3 2 3 1 1) :uniform t :sampled t)
          (desk-sampler desk) (gpu:sampler d)))
  (unless (eq atlas (first (desk-atlas desk)))
    (let ((texture (gpu:rgba-layers d cmd (pic:atlas-bytes atlas) (pic:atlas-size atlas) (pic:atlas-layers atlas))))
      (when (desk-atlas desk) (gpu:release-texture d (rest (desk-atlas desk))))
      (setf (desk-atlas desk) (cons atlas texture))))
  (gpu:mesh d cmd (desk-pictures desk) vertices (coerce (loop for i below (/ (length vertices) 10) collect i) 'vector)))
(defun sync-scene (desk d cmd)
  (unless (desk-blocks desk)
    (setf (desk-blocks desk)
          (gpu:build-pipeline d (concatenate 'string *camera-source* *block-source*)
                              *shade-source* '(3) :instances '(3 3 1 3 1) :uniform t)))
  (when (or (null (desk-meshes desk)) (s:dirty *game*) (running)
            (and (eq :walk (desk-page desk)) (geo:sky-color (s:live-world *game*))))
    (let* ((geo::*fog-origin* (when (eq :walk (desk-page desk))
                                (vector (aref (desk-walk desk) 0) (aref (desk-walk desk) 2))))
           (data (geometry)))
      (unless (equalp data (desk-last-data desk))
        (destructuring-bind (blocks faces indices pictures atlas) data
          (when (and (plusp (length indices)) (not (desk-faces desk)))
            (setf (desk-faces desk)
                  (gpu:build-pipeline d (concatenate 'string *camera-source* *face-source*)
                                      *shade-source* '(3 3 1) :uniform t)))
          (let ((new (list (gpu:mesh d cmd (desk-blocks desk) *corners* *indices* blocks))))
            (handler-case
                (progn
                  (when (plusp (length indices)) (push (gpu:mesh d cmd (desk-faces desk) faces indices) new))
                  (when atlas (push (picture-mesh desk d cmd pictures atlas) new)))
              (error (e) (dolist (mesh new) (gpu:release-mesh d mesh)) (error e)))
            (dolist (mesh (desk-meshes desk)) (gpu:release-mesh d mesh))
            (setf (desk-meshes desk) new (desk-last-data desk) data))))
      (setf (s:dirty *game*) nil))))
(defun note-frame (desk matrix)
  "The frame on show, a new one if it shows something no other did since the scene last changed."
  (let ((view (subseq matrix 0 16)) (projection (subseq matrix 16)))
    (when (or (s:dirty *game*) (desk-walker desk) (and (running) (not (paused *work*)))) (setf (desk-changed desk) (presented *work*)))
    (or (find-if (lambda (frame) (and (> (frame:frame-id frame) (desk-changed desk)) (equalp view (frame:frame-view frame)) (equalp projection (frame:frame-projection frame)))) (frames *work*))
        (lisp-graphics/studio/viewport:present-frame view projection (and (eq :walk (desk-page desk)) (desk-walker desk) (walker-things (desk-walker desk)))))))
(defun render-viewport (desk device cmd rect)
  (let ((matrix (matrices desk (/ (third rect) (fourth rect)))))
    (note-frame desk matrix)
    (if (and (eq (desk-page desk) :walk) (desk-walker desk))
        (draw-walk (desk-walker desk) device cmd rect matrix)
        (progn (sync-scene desk device cmd)
               (gpu:draw device cmd (desk-meshes desk) rect matrix (rest (desk-atlas desk)) (desk-sampler desk))))))

(defun render-scene (app d cmd)
  (let ((view (ui:bounds app "viewport")))
    (when view
      (render-viewport (desk app) d cmd
                       (mapcar (lambda (v) (floor (* v (win:scale app)))) view)))))

(defun scene-listening-position ()
  (let ((player (find-if #'lisp-graphics/scene/play:player-p (doc:world-actors (s:live-world *game*))))
        (camera (view-camera)))
    (if player
        (multiple-value-bind (x y z) (position-of player) (vector x (+ y 1) z))
        (vector (aref camera 0) (if (> (length camera) 5) (aref camera 5) 1) (aref camera 1)))))

(defun scene-sound (desk)
  (lisp-graphics/sdl/audio:sound-out (desk-sounds desk)
    (when (and (s:playing *game*) (member (desk-page desk) '(:scene :walk)) (not (and *mixer* (mixer-muted *mixer*))))
      (loop for (path name position gain radius rolloff pitch room) in (lisp-graphics/scene/sound:playing-sounds (s:live-world *game*))
            collect (lisp-graphics/audio::make-emitter :name (lisp-graphics/scene/presentation:declared-sound name) :clip 0 :position position :gain gain :id path
                                                         :ref radius :rolloff rolloff :pitch pitch :room room :offset 0)))
    :camera (let ((matrices (matrices desk 16/9)))
              (lisp-graphics/render::make-camera :view (subseq matrices 0 16) :projection (subseq matrices 16)
                                                 :eye (if (eq :walk (desk-page desk)) (subseq (desk-walk desk) 0 3) (scene-listening-position))))))
