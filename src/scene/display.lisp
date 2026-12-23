(defpackage #:lge2/scene/display
  (:use #:cl #:lge2/scene/document #:lge2/scene/play)
  (:local-nicknames (#:game #:lge2/game/protocol) (#:serve #:lge2/game/serve)
                    (#:sock #:lge2/serve/socket) (#:view #:lge2/wire/view)
                    (#:geo #:lge2/scene/geometry))
  (:export #:world-scene #:scene-game #:run-project #:ensure-client
           #:live-world #:playing #:held-keys #:camera #:selection #:dirty #:scene-lock
           #:review #:original #:octets #:floats #:packed #:*rig* #:setup-rig #:rig-frames))
(in-package #:lge2/scene/display)

(defvar *rig* nil)
(declaim (ftype function setup-rig rig-frames))

(defclass world-scene (lge2/core:scene)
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
   (fixed-palette :initform nil :accessor fixed-palette)
   (lock :initform (bordeaux-threads:make-lock "scene") :reader scene-lock))
  (:documentation "A simulation and its camera. Supply an instantiated WORLD via :WORLD."))

(defun advance-world (scene seconds)
  (when (playing scene)
    (if (observer scene)
        (funcall (observer scene) scene :advance (min .1 seconds))
        (advance (live-world scene) (min .1 seconds) (held-keys scene)))
    (lge2/core:invalidate scene)))

(defmethod lge2/core:advance ((scene world-scene) seconds)
  (advance-world scene seconds))

(defmethod lge2/core:next-wakeup ((scene world-scene))
  (when (playing scene) (/ 1.0 60)))

(defmethod lge2/core:describe-node ((scene world-scene))
  (append (call-next-method)
          (list :playing (playing scene) :actors (length (world-actors (live-world scene))))))

(defclass scene-game (world-scene game:game) ()
  (:documentation "A world presented through the network game host."))

(defmethod lge2/core:advance ((scene scene-game) seconds)
  "Preserve the server lock across simulation and the resulting wire sample."
  (game:tick scene seconds)
  (lge2/core:invalidate scene))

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
  (dolist (x numbers) (lge2/wire/blob:f32-into out (float x 1.0))))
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
    (lge2/gl/mesh:mesh "unit" :layout "corner" :verts (packed out)
                        :indices (coerce indices 'vector) :bounds '(-.5 -.5 -.5 .5 .5 .5))))

(defun setup-surfaces ()
  (lge2/gl/layout:deflayout "surface-corner" (corner 1 :f32))
  (lge2/gl/layout:deflayout "surface-data" (a 3 :f32) (b 3 :f32) (c 3 :f32)
                            (tint 3 :f32) (mark 1 :f32))
  (let ((v (octets)))
    (floats v 0 1 2)
    (lge2/gl/mesh:mesh "facet" :layout "surface-corner" :verts (packed v)
                       :indices #(0 1 2) :bounds '(-1 -1 -1 1 1 1)))
  (lge2/gl/program:program "surface" :uniforms '("u_projection" "u_camera")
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
  (lge2/gl/pass:pass "surfaces" :program "surface" :target "screen"
                     :priority 1 :depth-test t :depth-write t :cull nil))

(defun surface-changed-p (g)
  (let ((state (loop for a in (world-actors (live-world g))
                     when (actor-asset a)
                       collect (list a (multiple-value-list (position-of a))
                                     (property a "scale") (property a "colour")))))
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

(defmethod game:setup ((g scene-game))
  (lge2/gl/layout:deflayout "corner" (point 3 :f32))
  (lge2/gl/layout:deflayout "units" (base 3 :f32) (size 3 :f32)
                            (angle 1 :f32) (tint 3 :f32) (mark 1 :f32))
  (lge2/gl/target:deftarget "screen" :width 1280 :height 800)
  (cube)
  (setup-surfaces)
  (lge2/gl/program:program "blocks"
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
  (lge2/gl/pass:pass "objects" :program "blocks" :target "screen"
                     :clear '(.093 .112 .15 1) :clear-mask '(:colour :depth)
                     :depth-test t :depth-write t :cull nil))

(defun view-frame (g)
  (multiple-value-bind (view projection eye) (geo:view-matrices (camera g))
    (observed (view:view :projection projection :camera view :eye eye) "camera")))

(defun draw-frame (g)
  (let* ((out (octets))
         (n (geo:emit-blocks (shapes (live-world g)) (selection g)
                             (lambda (&rest row) (apply #'floats out row)))))
    (observed (view:draws :pass "objects" :mesh "unit" :instances n :layout "units" :data (packed out))
              "objects")))

(defun begin-sample (g)
  (when (observer g) (funcall (observer g) g :sample nil)))

(defmethod game:greet ((g scene-game) id)
  (call-next-method)
  (bordeaux-threads:with-lock-held ((scene-lock g))
    (let ((*sample-id* (begin-sample g)))
      (sock:send-to id (view:grab :lock nil))
      (sock:send-to id (view-frame g) :key view:+view-key+)
      (sock:send-to id (surface-frame g) :key (view:draws-key "surfaces" "facet"))
      (when *rig* (rig-frames g id))
      (sock:send-to id (draw-frame g) :key (view:draws-key "objects" "unit")))))

(defmethod game:tick ((g scene-game) seconds)
  (bordeaux-threads:with-lock-held ((scene-lock g))
    (advance-world g seconds)
    (when (or (dirty g) (playing g))
      (let ((*sample-id* (begin-sample g)))
        (unless (and (eq (dirty g) :pose) (null *sample-id*))
          (when (dirty g) (sock:broadcast (view-frame g) :key view:+view-key+))
          (when (or (surface-changed-p g) (dirty g))
            (sock:broadcast (surface-frame g) :key (view:draws-key "surfaces" "facet")))
          (sock:broadcast (draw-frame g) :key (view:draws-key "objects" "unit")))
        (when *rig* (rig-frames g nil))))
    (setf (dirty g) nil)))

(defun key-change (g code down)
  (if down
      (unless (member code (held-keys g) :test #'equal)
        (push code (held-keys g))
        (when (equal code "KeyE")
          (if (observer g) (funcall (observer g) g :trigger nil)
              (trigger (live-world g)))))
      (setf (held-keys g) (remove code (held-keys g) :test #'equal))))

(defmethod game:act ((g scene-game) id frame)
  (declare (ignore id))
  (when (equal "act" (lge2/wire/frame:frame-type frame))
    (bordeaux-threads:with-lock-held ((scene-lock g))
      (when (playing g)
        (key-change g (lge2/wire/scene:act-name frame) (lge2/wire/scene:act-down frame))))))

(defun ensure-client ()
  "Build the scene browser client if missing or stale. This sets the client
build root to output/scene-client/ under the LGE2 system directory."
  (setf lge2/build/client:*root* (asdf:system-relative-pathname :lge2 "output/scene-client/"))
  (when (or (lge2/build/client:stale-sources)
            (not (probe-file (merge-pathnames "static/jscl.js" (lge2/build/client:root)))))
    (lge2/build/jscl:compile-client)))

(defun run-project (path &key (port 8391))
  "Load PATH and serve its entry scene on PORT, normally 8391. Call in a
fresh Lisp image after registering any required kinds and rig. The game
runs without Studio or generator providers. Stop it with LGE2/GAME/SERVE:STOP."
  (when (serve:current) (error "Run this project in a fresh Lisp image"))
  (let ((world (instantiate (load-project path))))
    (ensure-client)
    (serve:start 'scene-game :name "LGE Scene" :port port :world world)))
