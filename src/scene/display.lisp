(defpackage #:lisp-graphics/scene/display
  (:use #:cl #:lisp-graphics/scene/document #:lisp-graphics/scene/play)
  (:local-nicknames (#:game #:lisp-graphics/game/protocol)
                    (#:view #:lisp-graphics/wire/view)
                    (#:geo #:lisp-graphics/scene/geometry) (#:pic #:lisp-graphics/scene/picture))
  (:export #:world-scene #:scene-game
           #:live-world #:playing #:held-keys #:camera #:selection #:dirty #:scene-lock
           #:review #:original #:octets #:floats #:packed #:*rig* #:setup-rig))
(in-package #:lisp-graphics/scene/display)

(defvar *rig* nil)
(declaim (ftype function setup-rig))

(defclass world-scene (lisp-graphics/core:scene)
  ((world :initarg :world :accessor live-world)
   (playing :initarg :playing :initform t :accessor playing)
   (keys :initform nil :accessor held-keys)
   (camera :initform #(0 0 14 .55 .63) :accessor camera)
   (selection :initform "" :accessor selection)
   (surface-state :initform nil :accessor surface-state)
   (review :initform #(-1 -1 0) :accessor review)
   (original :initform nil :accessor original)
   (dirty :initform t :accessor dirty)
   (observer :initarg :observer :initform nil :reader observer)
   (lock :initform (lisp-graphics/implementation:make-mutex :name "scene") :reader scene-lock))
  (:documentation "A simulation and its camera. Supply an instantiated WORLD via :WORLD."))

(defun advance-world (scene seconds)
  (when (playing scene)
    (if (observer scene)
        (funcall (observer scene) scene :advance (min .1 seconds))
        (advance (live-world scene) (min .1 seconds) (held-keys scene)))
    (lisp-graphics/core:invalidate scene)))

(defmethod lisp-graphics/core:advance ((scene world-scene) seconds)
  (advance-world scene seconds))

(defmethod lisp-graphics/core:next-wakeup ((scene world-scene))
  (when (playing scene) (/ 1.0 60)))

(defmethod lisp-graphics/core:describe-node ((scene world-scene))
  (append (call-next-method)
          (list :playing (playing scene) :actors (length (world-actors (live-world scene))))))

(defclass scene-game (world-scene game:game) ()
  (:documentation "A world with render declarations for game hosts and offline export."))

(defmethod game:tick ((scene scene-game) seconds)
  (advance-world scene seconds))

(defmethod lisp-graphics/core:advance ((scene scene-game) seconds)
  "Preserve the server lock across simulation and the resulting wire sample."
  (game:tick scene seconds)
  (lisp-graphics/core:invalidate scene))

(setf (documentation 'live-world 'function) "Return the current edit preview or running world. Acquire SCENE-LOCK before changing it."
      (documentation 'playing 'function) "True while ticks should advance the simulation. False during editing and pause."
      (documentation 'held-keys 'function) "List of physical key codes currently held by the player."
      (documentation 'camera 'function) "Orthographic view vector of center X, center Z, span, yaw and elevation in radians."
      (documentation 'selection 'function) "Actor path highlighted by the renderer. The empty string clears selection."
      (documentation 'review 'function) "Part index, weight joint index and isolation flag for mesh inspection. Index -1 clears a filter."
      (documentation 'original 'function) "When true, sample the rig without applying correction keys."
      (documentation 'dirty 'function) "Request a display update. T refreshes the whole scene and :POSE refreshes only the figures."
      (documentation 'scene-lock 'function) "Mutex shared by game ticks, editor commands and display updates.")

(defun octets ()
  "Allocate a growable byte buffer for one set of draw instances."
  (make-array 256 :element-type '(unsigned-byte 8) :fill-pointer 0 :adjustable t))
(defun floats (out &rest numbers)
  "Append NUMBERS as single-precision floats to the byte buffer OUT."
  (dolist (x numbers) (lisp-graphics/wire/blob:f32-into out (float x 1.0))))
(defun packed (v)
  "Return a simple byte vector containing the active bytes of V."
  (coerce v '(simple-array (unsigned-byte 8) (*))))

(defun cube ()
  (let ((out (octets)) (indices nil))
    (dotimes (i 8)
      (dotimes (axis 3) (floats out (if (logbitp axis i) .5 -.5))))
    (dotimes (axis 3)
      (dolist (base (list 0 (ash 1 axis)))
        (let ((b (+ base (ash 1 (mod (1+ axis) 3))))
              (c (+ base (ash 1 (mod (+ 2 axis) 3)))))
          (setf indices (append indices (list base b c b (+ b c (- base)) c))))))
    (lisp-graphics/gl/mesh:mesh "unit" :layout "corner" :verts (packed out)
                        :indices (coerce indices 'vector) :bounds '(-.5 -.5 -.5 .5 .5 .5))))

(defun setup-surfaces ()
  (lisp-graphics/gl/layout:deflayout "surface-corner" (corner 1 :f32))
  (lisp-graphics/gl/layout:deflayout "surface-data" (a 3 :f32) (b 3 :f32) (c 3 :f32)
                            (tint 3 :f32) (mark 1 :f32))
  (let ((v (octets)))
    (floats v 0 1 2)
    (lisp-graphics/gl/mesh:mesh "facet" :layout "surface-corner" :verts (packed v)
                       :indices #(0 1 2) :bounds '(-1 -1 -1 1 1 1)))
  (lisp-graphics/gl/program:program "surface" :uniforms '("u_projection" "u_camera")
    :vertex "layout(location=0) in float corner;
layout(location=1) in vec3 a;
layout(location=2) in vec3 b;
layout(location=3) in vec3 c;
layout(location=4) in vec3 tint;
layout(location=5) in float mark;
uniform mat4 u_projection,u_camera;
out vec3 pos,colour;
void main(){
  pos=corner<.5?a:corner<1.5?b:c;
  colour=mix(tint,vec3(1.,.76,.25),mark*.52);
  gl_Position=u_projection*u_camera*vec4(pos,1.);
}"
    :fragment "in vec3 pos,colour;
out vec4 frag;
void main(){
  vec3 n=normalize(cross(dFdx(pos),dFdy(pos)));
  frag=vec4(colour*(.68+.45*dot(n,normalize(vec3(-.45,.85,.35)))),1.);
}")
  (lisp-graphics/gl/pass:pass "surfaces" :program "surface" :target "screen"
                     :priority 1 :depth-test t :depth-write t :cull nil))

(defun surface-changed-p (g)
  (let ((state (loop for a in (world-actors (live-world g))
                     when (actor-asset a)
                       collect (list a (multiple-value-list (position-of a))
                                     (property a "scale") (property a "colour") (property a "image")))))
    (unless (equal state (surface-state g))
      (setf (surface-state g) state)
      t)))

(defvar *sample-id* nil)

(defun observed (frame stream)
  (when *sample-id*
    (setf (gethash "sample" frame) *sample-id* (gethash "stream" frame) stream))
  frame)

(defun surface-frame (g)
  (let* ((out (octets))
         (n (geo:emit-surfaces (live-world g) (selection g)
                               (lambda (&rest row) (apply #'floats out row)))))
    (observed (view:draws :pass "surfaces" :mesh "facet" :layout "surface-data" :instances n :data (packed out))
              "surfaces")))

(defun picture-frame (g)
  (let ((out (octets)) (world (live-world g)))
    (pic:send-image (pic:atlas-for world))
    (let ((n (pic:emit-pictures world (selection g) (lambda (&rest row) (apply #'floats out row)))))
      (observed (view:draws :pass "pictures" :mesh "facet" :layout "picture-data" :instances n :data (packed out)) "pictures"))))

(defun declare-world ()
  (lisp-graphics/gl/layout:deflayout "corner" (point 3 :f32))
  (lisp-graphics/gl/layout:deflayout "units" (base 3 :f32) (size 3 :f32)
                            (angle 1 :f32) (tint 3 :f32) (mark 1 :f32))
  (lisp-graphics/gl/target:deftarget "screen" :width 1280 :height 800)
  (cube)
  (setup-surfaces)
  (pic:declare-pictures)
  (lisp-graphics/gl/program:program "blocks"
    :uniforms '("u_projection" "u_camera")
    :vertex "layout(location=0) in vec3 point;
layout(location=1) in vec3 base;
layout(location=2) in vec3 extent;
layout(location=3) in float angle;
layout(location=4) in vec3 tint;
layout(location=5) in float mark;
uniform mat4 u_projection, u_camera;
out vec3 p, rgb, local;
flat out float tag;
void main(){
  float c=cos(angle), s=sin(angle);
  p=point*extent;
  p.xz=mat2(c,-s,s,c)*p.xz;
  p+=base; rgb=tint; tag=mark; local=point;
  gl_Position=u_projection*u_camera*vec4(p,1.);
}"
    :fragment "in vec3 p, rgb, local;
flat in float tag;
out vec4 frag;
void main(){
  vec3 n=normalize(cross(dFdx(p),dFdy(p)));
  vec3 col=rgb*(.72+.36*dot(n,normalize(vec3(-.45,.85,.35))));
  if(tag<0.){
    vec2 lines=abs(fract(p.xz-.5)-.5)/max(fwidth(p.xz),vec2(.0001));
    col=mix(rgb,vec3(.37,.46,.55),.44*(1.-min(min(lines.x,lines.y),1.)));
    if(abs(p.z)<.019) col=vec3(.61,.29,.34);
    if(abs(p.x)<.019) col=vec3(.23,.51,.65);
    col=mix(col,vec3(.093,.112,.15),smoothstep(10.,35.,length(p.xz)));
  }else if(tag>0.){
    vec3 a=abs(local);
    vec3 d=(.5-a)/max(fwidth(local),vec3(.0001));
    float edge=min(max(d.x,d.y),min(max(d.x,d.z),max(d.y,d.z)));
    col=mix(col,vec3(1.,.76,.25),1.-smoothstep(1.,2.,edge));
  }
  frag=vec4(col,1.);
}")
  (when *rig* (setup-rig))
  (lisp-graphics/gl/pass:pass "objects" :program "blocks" :target "screen"
                     :clear '(.093 .112 .15 1) :clear-mask '(:colour :depth)
                     :depth-test t :depth-write t :cull nil))

(defmethod game:setup ((g scene-game)) (declare-world))

(defun view-frame (g)
  (multiple-value-bind (view projection eye) (geo:view-matrices (camera g))
    (observed (view:view :projection projection :camera view :eye eye) "camera")))

(defun draw-frame (g)
  (let* ((out (octets))
         (n (geo:emit-blocks (pic:plain-shapes (live-world g)) (selection g)
                             (lambda (&rest row) (apply #'floats out row)))))
    (observed (view:draws :pass "objects" :mesh "unit" :instances n :layout "units" :data (packed out))
              "objects")))

(defun begin-sample (g)
  (when (observer g) (funcall (observer g) g :sample nil)))

(defun key-change (g code down)
  (if down
      (unless (member code (held-keys g) :test #'equal)
        (push code (held-keys g))
        (when (equal code "KeyE")
          (if (observer g) (funcall (observer g) g :trigger nil)
              (trigger (live-world g)))))
      (setf (held-keys g) (remove code (held-keys g) :test #'equal))))

(defmethod lisp-graphics/core:handle-event ((scene world-scene) event)
  (when (and (consp event) (eq (car event) :trigger))
    (trigger (live-world scene) (second event))
    (lisp-graphics/core:invalidate scene)
    (return-from lisp-graphics/core:handle-event t))
  (let ((code (and (consp event) (member (first event) '(:key :key-up))
                   (cdr (assoc (second event) '((4 . "KeyA") (7 . "KeyD") (8 . "KeyE")
                                                 (22 . "KeyS") (26 . "KeyW")))))))
    (if code
        (progn (key-change scene code (eq (first event) :key))
               (lisp-graphics/core:invalidate scene) t)
        (call-next-method))))
