(defpackage #:lisp-graphics/scene/picture
  (:use #:cl #:lisp-graphics/scene/document #:lisp-graphics/scene/play)
  (:local-nicknames (#:geo #:lisp-graphics/scene/geometry) (#:resource #:lisp-graphics/resource) (#:tex #:lisp-graphics/gl/texture))
  (:documentation "Resources drawn on boxes and meshes. Every picture a scene uses is a layer of one texture.")
  (:export #:picture-of #:plain-shapes #:emit-pictures #:picture-state #:atlas #:atlas-for #:atlas-size #:atlas-layers #:atlas-bytes #:declare-pictures #:current-image #:send-image #:+row+))
(in-package #:lisp-graphics/scene/picture)

(defconstant +row+ 20)
(defparameter *largest* 1024)
(defclass atlas ()
  ((entries :initarg :entries :reader atlas-entries) (size :initarg :size :reader atlas-size) (layers :initarg :layers :reader atlas-layers)
   (bytes :initarg :bytes :reader atlas-bytes) (image :initform nil :accessor atlas-image))
  (:documentation "Square pictures of one size, each frame a layer. An entry is a name, its revision, first layer, frame count and frames per second."))
(setf (documentation 'atlas-size 'function) "How many pixels wide and high every layer is."
      (documentation 'atlas-layers 'function) "How many layers there are, one a frame."
      (documentation 'atlas-bytes 'function) "The RGBA bytes of every layer, one after another.")
(defvar *atlas* (make-instance 'atlas :entries nil :size 1 :layers 1 :bytes (make-array 4 :element-type '(unsigned-byte 8) :initial-element 255)))
(defvar *atlas-lock* (lisp-graphics/implementation:make-mutex :name "pictures"))

(defun picture-of (actor)
  "The resource drawn on ACTOR, or NIL."
  (let ((name (property actor "image")))
    (when (and name (string/= name ""))
      (let ((resource (ignore-errors (resource:named name))))
        (when (and resource (member :image (resource:makes (resource:name resource)))) (resource:name resource))))))
(defun plain-shapes (world)
  "The boxes of WORLD that have no picture."
  (let ((pictured (loop for actor in (world-actors world) when (picture-of actor) collect (actor-path actor))))
    (if pictured (remove-if (lambda (box) (member (aref box 0) pictured :test #'equal)) (shapes world)) (shapes world))))

(defun entry-stamp (name) (ignore-errors (list (namestring (resource:as name :image)) (resource:revision name))))
(defun read-layers (names)
  (let* ((read (loop for (name stamp) in names
                     collect (multiple-value-bind (bytes width height) (tex:png-octets (first stamp))
                               (multiple-value-bind (count fps) (resource:frames name) (list name stamp bytes width height count fps)))))
         (largest (loop for (nil nil nil width height count) in read maximize (max (floor width count) height)))
         (size (min *largest* (max 1 (ash 1 (integer-length (1- (max 1 largest))))))) (layers (loop for row in read sum (sixth row)))
         (out (make-array (* 4 size size (max 1 layers)) :element-type '(unsigned-byte 8) :initial-element 255)) (layer 0) (entries nil))
    (loop for (name stamp bytes width height count fps) in read for wide = (floor width count)
          do (push (list name stamp layer count fps) entries)
             (dotimes (frame count)
               (dotimes (y size)
                 (dotimes (x size)
                   (replace out bytes :start1 (* 4 (+ x (* size (+ y (* size layer))))) :end1 (* 4 (1+ (+ x (* size (+ y (* size layer))))))
                                      :start2 (* 4 (+ (* frame wide) (floor (* x wide) size) (* width (floor (* y height) size)))))))
               (incf layer)))
    (make-instance 'atlas :entries entries :size size :layers (max 1 layers) :bytes out)))
(defun atlas-for (world)
  "The pictures WORLD and every scene before it use, read again when one changed."
  (lisp-graphics/implementation:with-recursive-lock (*atlas-lock*)
    (let* ((names (union (remove-duplicates (remove nil (mapcar #'picture-of (world-actors world)))) (mapcar #'first (atlas-entries *atlas*))))
           (wanted (loop for name in names for stamp = (entry-stamp name) when stamp collect (list name stamp))))
      (unless (and (= (length wanted) (length (atlas-entries *atlas*)))
                   (every (lambda (row) (equal (second row) (second (assoc (first row) (atlas-entries *atlas*))))) wanted))
        (setf *atlas* (read-layers wanted)))
      *atlas*)))
(defun current-image (atlas)
  "ATLAS as a texture for a render graph."
  (or (atlas-image atlas) (setf (atlas-image atlas) (apply #'lisp-graphics/render:image "pictures" (image-options atlas)))))
(defun image-options (atlas)
  (list :kind :2d-array :width (atlas-size atlas) :height (atlas-size atlas) :layers (atlas-layers atlas) :levels (list (atlas-bytes atlas)) :min-filter :nearest :mag-filter :nearest))
(defvar *sent* nil)
(lisp-graphics/app/runtime:register-local '*sent* (constantly nil))
(defun send-image (atlas)
  "Declare ATLAS for clients that hold no render graph."
  (unless (eq atlas *sent*) (apply #'tex:texture "pictures" (image-options atlas)) (setf *sent* atlas)))

(defun box-faces (box repeat emit)
  (destructuring-bind (x y z w h d yaw) (coerce (subseq box 1 8) 'list)
    (let ((c (cos yaw)) (s (sin yaw)) (size (vector w h d)))
      (flet ((point (p) (let ((u (* w (aref p 0))) (v (* d (aref p 2)))) (list (+ x (* c u) (* s v)) (+ y (* h (aref p 1))) (+ z (- (* c v) (* s u)))))))
        (dotimes (axis 3)
          (dolist (side '(-1/2 1/2))
            (let* ((across (if (= axis 0) 2 0)) (down (if (= axis 1) 2 1)) (flip (if (or (and (= axis 0) (plusp side)) (and (= axis 2) (minusp side))) -1 1))
                   (corners (loop for (i j) in '((-1/2 -1/2) (1/2 -1/2) (1/2 1/2) (-1/2 1/2))
                                  collect (let ((p (vector 0 0 0)))
                                            (setf (aref p axis) side (aref p across) i (aref p down) j)
                                            (list (point p) (list (* (+ 1/2 (* flip i)) (if (plusp repeat) (/ (aref size across) repeat) 1))
                                                                  (* (if (= axis 1) (+ 1/2 j) (- 1/2 j)) (if (plusp repeat) (/ (aref size down) repeat) 1))))))))
              (destructuring-bind (a b c d) corners (funcall emit a b c) (funcall emit a c d)))))))))
(defun mesh-faces (actor repeat emit)
  (let* ((points (mesh-points actor)) (source (field (field (actor-asset actor) "artifact") "positions")) (indices (mesh-indices actor)) (repeat (if (plusp repeat) repeat 1)))
    (flet ((at (points i) (subseq points (* 3 i) (+ 3 (* 3 i)))))
      (loop for i below (length indices) by 3
            do (let* ((ids (loop for j below 3 collect (aref indices (+ i j)))) (local (mapcar (lambda (id) (at source id)) ids))
                      (u (map 'vector #'- (second local) (first local))) (v (map 'vector #'- (third local) (first local)))
                      (normal (vector (abs (- (* (aref u 1) (aref v 2)) (* (aref u 2) (aref v 1)))) (abs (- (* (aref u 2) (aref v 0)) (* (aref u 0) (aref v 2)))) (abs (- (* (aref u 0) (aref v 1)) (* (aref u 1) (aref v 0))))))
                      (axis (position (reduce #'max normal) normal)))
                 (apply emit (loop for id in ids for p in local
                                   collect (list (coerce (at points id) 'list) (list (/ (aref p (if (= axis 0) 2 0)) repeat) (/ (- (aref p (if (= axis 1) 2 1))) repeat))))))))))
(defun emit-pictures (world selected emit)
  "Call EMIT with the 20 numbers of each triangle with a picture. They are three XYZ
corners, three UV pairs, a tint, the selection mark and a texture layer. Return the count."
  (let ((n 0) (boxes nil) (atlas nil))
    (dolist (actor (world-actors world) n)
      (let ((name (picture-of actor)))
        (when name
          (setf atlas (or atlas (atlas-for world)))
          (let ((entry (assoc name (atlas-entries atlas))))
            (when entry
              (destructuring-bind (first count fps) (cddr entry)
                (let ((colour (property actor "colour")) (repeat (property actor "repeat")) (layer (+ first (mod (floor (* fps (world-clock world))) count))))
                  (flet ((face (a b c)
                           (incf n)
                           (apply emit (append (first a) (first b) (first c) (second a) (second b) (second c)
                                               (list (geo::channel colour 1) (geo::channel colour 3) (geo::channel colour 5) (geo::mark (actor-path actor) selected) layer)))))
                    (if (actor-asset actor) (mesh-faces actor repeat #'face)
                        (dolist (box (or boxes (setf boxes (shapes world)))) (when (equal (aref box 0) (actor-path actor)) (box-faces box repeat #'face))))))))))))))

(defun declare-pictures ()
  "Declare the shader, layout and pass that draw boxes and meshes with a picture."
  (lisp-graphics/gl/layout:deflayout "picture-data" (a 3 :f32) (b 3 :f32) (c 3 :f32) (ua 2 :f32) (ub 2 :f32) (uc 2 :f32) (tint 3 :f32) (mark 1 :f32) (layer 1 :f32))
  (setf *sent* nil)
  (send-image *atlas*)
  (lisp-graphics/gl/program:program "pictures" :uniforms '("u_projection" "u_camera" "u_pictures")
    :vertex "layout(location=0) in float corner;
layout(location=1) in vec3 a;
layout(location=2) in vec3 b;
layout(location=3) in vec3 c;
layout(location=4) in vec2 ua;
layout(location=5) in vec2 ub;
layout(location=6) in vec2 uc;
layout(location=7) in vec3 tint;
layout(location=8) in float mark;
layout(location=9) in float layer;
uniform mat4 u_projection,u_camera;
out vec3 pos,colour,at;
out float chosen;
void main(){
  pos=corner<.5?a:corner<1.5?b:c;
  at=vec3(corner<.5?ua:corner<1.5?ub:uc,layer);
  colour=tint; chosen=mark;
  gl_Position=u_projection*u_camera*vec4(pos,1.);
}"
    :fragment "in vec3 pos,colour,at;
in float chosen;
uniform sampler2DArray u_pictures;
out vec4 frag;
void main(){
  vec4 c=texture(u_pictures,at);
  if(c.a<.5) discard;
  vec3 n=normalize(cross(dFdx(pos),dFdy(pos)));
  frag=vec4(mix(c.rgb*colour,vec3(1.,.76,.25),chosen*.4)*(.72+.36*dot(n,normalize(vec3(-.45,.85,.35)))),1.);
}")
  (lisp-graphics/gl/pass:pass "pictures" :program "pictures" :target "screen" :priority 1 :depth-test t :depth-write t :cull nil
                                         :textures '(("pictures" . "u_pictures"))))
