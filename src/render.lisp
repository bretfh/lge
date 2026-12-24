(defpackage #:lisp-graphics/render
  (:use #:cl)
  (:local-nicknames (#:rt #:lisp-graphics/app/runtime)
                    (#:layout #:lisp-graphics/gl/layout)
                    (#:mesh #:lisp-graphics/gl/mesh)
                    (#:pass #:lisp-graphics/gl/pass))
  (:documentation "Declare geometry and render passes without a server or window.
LAYOUT describes a vertex. MESH supplies bytes and indices. PASS connects
a PROGRAM to a TARGET. READ-GLB imports a character, READ-SCENE imports
a static scene. Use SAMPLE-POSE for an engine clip on a registered skeleton.")
  (:import-from #:lisp-graphics/gl/layout #:layout)
  (:import-from #:lisp-graphics/gl/mesh #:mesh)
  (:import-from #:lisp-graphics/gl/program #:program)
  (:import-from #:lisp-graphics/gl/target #:target)
  (:import-from #:lisp-graphics/gl/texture #:texture)
  (:import-from #:lisp-graphics/gl/pass #:pass)
  (:import-from #:lisp-graphics/gl/gltf #:read-glb #:read-scene #:joint-of #:anim-named)
  (:import-from #:lisp-graphics/gl/motion #:pose-buffer #:sample-pose #:pose-palette)
  (:export #:shade #:sprites #:draw #:draw-world #:camera #:pose #:draws
           #:draw-name #:draw-pass #:draw-mesh #:draw-layout #:draw-instances #:draw-data
           #:layout #:mesh #:texture #:program #:target #:pass
           #:read-scene #:read-glb #:joint-of #:anim-named
           #:pose-buffer #:sample-pose #:pose-palette))

(in-package #:lisp-graphics/render)

(dolist (table '(layout::*layouts* mesh::*meshes* pass::*passes*
                 lisp-graphics/gl/target::*targets* lisp-graphics/gl/program::*programs*
                 lisp-graphics/gl/texture::*textures* lisp-graphics/gl/font::*fonts*
                 lisp-graphics/gl/skin::*skeletons* lisp-graphics/gl/skin::*clips*
                 lisp-graphics/gl/shader::*entities* lisp-graphics/gl/shader::*made*))
  (lisp-graphics/gl/bulk:local-table table))

(defstruct draw name pass mesh layout instances data)
(setf (documentation 'draw-name 'function) "Stable draw identifier within the contributing node."
      (documentation 'draw-pass 'function) "Name of the pass that schedules this draw."
      (documentation 'draw-mesh 'function) "Name of the static mesh used for this draw."
      (documentation 'draw-layout 'function) "Instance row layout name, or NIL for a single mesh."
      (documentation 'draw-instances 'function) "Row count, including zero for an empty batch, or NIL for a single mesh."
      (documentation 'draw-data 'function) "Snapshot of the packed instance bytes. Treat as read-only.")
(defstruct camera projection view eye)
(defstruct (pose (:conc-name joint-)) skeleton palette)

(defstruct parameters pass uniforms floats ints rates)

(defun overrides-p (private shared)
  (typecase private
    (camera (camera-p shared))
    (pose (and (pose-p shared) (equal (joint-skeleton private) (joint-skeleton shared))))
    (parameters (and (parameters-p shared) (equal (parameters-pass private) (parameters-pass shared))))))

(defun output-for (host viewer)
  "A viewer can replace the shared camera, pose or pass parameters and add draws."
  (let ((shared (rt:contributions host))
        (private (when viewer (rt:private-output (rt:require-viewer host viewer)))))
    (if private
        (append (remove-if (lambda (entry)
                             (some (lambda (row) (overrides-p (cdr row) (cdr entry))) private))
                           shared)
                private)
        shared)))

(defun draws (host &optional viewer)
  "Read the last sample's shared draws or include VIEWER's private draws. Treat buffers as immutable."
  (loop for (id . item) in (output-for host viewer) when (draw-p item) collect item))

(defun draw (host name &key pass mesh instances layout data)
  "Submit a named mesh from CORE:RENDER. Omit INSTANCES for a plain mesh.
Supply LAYOUT, a row count and octets for instancing. Zero clears the draw.
Names are local to the rendering node. DATA can be reused after this call."
  (check-type name string)
  (unless (and (pass:named pass) (eq :draws (pass:kind (pass:named pass))))
    (error "Expected a declared draw pass, got ~S" pass))
  (unless (mesh:named mesh) (error "No mesh named ~S" mesh))
  (cond (instances
         (check-type instances (integer 0 *))
         (when (and (zerop instances) (null data))
           (setf data (make-array 0 :element-type '(unsigned-byte 8))))
         (check-type data (vector (unsigned-byte 8)))
         (unless (and (layout:named layout)
                      (= instances (layout:row-count (layout:named layout) (length data))))
           (error "~S expects ~D rows of layout ~S" name instances layout)))
        ((or data layout) (error "Supply an instance count with row data")))
  (rt:submit host name (make-draw :name name :pass pass :mesh mesh :layout layout
                                  :instances instances :data (copy-seq data))))

(defun camera (host &key projection view eye)
  "Set the scene's column-major projection and view matrices and eye XYZ."
  (unless (and (= 16 (length projection) (length view)) (= 3 (length eye)))
    (error "Expected two 4x4 matrices and an XYZ eye"))
  (rt:submit host :camera (make-camera :projection (copy-seq projection)
                                       :view (copy-seq view) :eye (copy-seq eye))))

(defun pose (host skeleton palette)
  "Supply the animated joint matrices for SKELETON in column-major order."
  (let ((count (lisp-graphics/gl/skin:joint-count (lisp-graphics/gl/skin:skeleton-named skeleton))))
    (unless (= (* 16 count) (length palette)) (error "Wrong palette size for ~A" skeleton))
    (rt:submit host (list :pose skeleton)
               (make-pose :skeleton skeleton :palette (copy-seq palette)))))

(defgeneric draw-world (host world &key camera selection review original)
  (:documentation "Present WORLD with a fitted or explicit camera. Load lisp-graphics/scene for this method."))

(defun shade (host pass entity)
  "Snapshot the uniform slots of shader ENTITY for PASS on this frame."
  (unless (pass:named pass) (error "Undeclared pass ~S" pass))
  (let ((fields (lisp-graphics/gl/shader:effective-uniforms (class-of entity))))
    (multiple-value-bind (floats ints rates) (lisp-graphics/gl/uniform:pack-values fields entity)
      (rt:submit host (list :parameters pass)
                 (make-parameters :pass pass :uniforms fields :floats floats :ints ints :rates rates)))))

(defun sprite-geometry (name shape fragment clear width height)
  (let ((out (make-array 0 :element-type '(unsigned-byte 8) :adjustable t :fill-pointer 0)))
    (dolist (xy (ecase shape (:quad '(-.5 -.5 .5 -.5 .5 .5 -.5 .5)) (:dart '(1. 0. -.7 .55 -.7 -.55))))
      (lisp-graphics/wire/blob:f32-into out (float xy 1f0)))
    (layout "sprite-corner" '(point 2 :f32))
    (layout "sprite-row" '(placement 4 :u16 :integer t) '(tint 1 :u32 :integer t))
    (mesh name :layout "sprite-corner" :verts (copy-seq out)
               :indices (if (eq shape :quad) #(0 1 2 0 2 3) #(0 1 2)) :bounds '(-1 -1 0 1 1 0)))
  (unless (lisp-graphics/gl/target:named "screen") (target "screen" :width width :height height))
  (program name :uniforms '("u_time")
    :vertex (format nil "layout(location=0) in vec2 point;
layout(location=1) in uvec4 placement;
layout(location=2) in uint tint;
out vec3 v_color;
void main(){
 float a=float(placement.z)/~F-~F;
 vec2 d=mat2(cos(a),sin(a),-sin(a),cos(a))*point*float(placement.w);
 vec2 xy=vec2(placement.xy)/65535.+d/vec2(~D.,~D.);
 gl_Position=vec4(xy*vec2(2.,-2.)+vec2(-1.,1.),0.,1.);
 v_color=vec3((tint>>16u)&255u,(tint>>8u)&255u,tint&255u)/255.;
}" lisp-graphics/shared/scalar:+angle-scale+ lisp-graphics/shared/scalar:+pi+ width height)
    :fragment fragment)
  (pass name :program name :target "screen" :blend :alpha :depth-write nil
             :clear (when clear (concatenate 'vector clear #(1))) :clear-mask (when clear '(:colour)))
  t)

(defun sprites (host name packed tints &key (shape :quad) clear
                        (width (lisp-graphics/app:width host)) (height (lisp-graphics/app:height host))
                        (fragment "in vec3 v_color; out vec4 frag; void main(){frag=vec4(v_color,1.);}"))
  "Draw packed X, Y, angle and size U16 tuples with RGB integer tints.
Use :QUAD or :DART. Set CLEAR to an RGB triple on a background layer.
Empty streams retire the previous instances. NAME identifies the layer."
  (check-type width (integer 1 *)) (check-type height (integer 1 *))
  (unless (= (length packed) (* 4 (length tints))) (error "Mismatched sprite rows"))
  (rt:local host (list :sprites name)
            (lambda () (sprite-geometry name shape fragment clear width height)))
  (let* ((n (length tints)) (data (make-array (* 12 n) :element-type '(unsigned-byte 8))))
    (dotimes (i n)
      (dotimes (j 4)
        (let ((at (+ (* 12 i) (* 2 j))) (v (aref packed (+ (* 4 i) j))))
          (setf (aref data at) (ldb (byte 8 0) v) (aref data (1+ at)) (ldb (byte 8 8) v))))
      (dotimes (j 4) (setf (aref data (+ (* 12 i) 8 j)) (ldb (byte 8 (* j 8)) (aref tints i)))))
    (draw host name :pass name :mesh name :instances n :layout "sprite-row" :data data)))
