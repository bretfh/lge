(defpackage #:lisp-graphics/scene/picture
  (:use #:cl #:lisp-graphics/scene/document #:lisp-graphics/scene/play)
  (:local-nicknames (#:geo #:lisp-graphics/scene/geometry) (#:resource #:lisp-graphics/resource) (#:tex #:lisp-graphics/gl/texture))
  (:documentation "Resources drawn on boxes and meshes. Every picture a scene uses is a layer of one texture.")
  (:export #:register-material-shader #:material-shaders #:bake-surface
           #:picture-of #:plain-shapes #:emit-pictures #:picture-state #:atlas #:atlas-for #:atlas-size #:atlas-layers #:atlas-bytes #:declare-pictures #:current-image #:send-image #:+row+))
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

(defvar *material-shaders* (object))

(defun register-material-shader (name function)
  "Register a trusted Lisp material function of material, U, V and RGB integer.
Only names and material values are saved in a project. Return an RGB integer."
  (check-type name string) (check-type function function)
  (setf (gethash name *material-shaders*) function)
  name)
(defun material-shaders ()
  "Return the currently registered material shader names."
  (sort (loop for k being the hash-keys of *material-shaders* collect k) #'string<))
(defun mix-rgb (a b weight)
  (loop for shift in '(0 8 16)
        sum (ash (round (+ (* (- 1 weight) (ldb (byte 8 shift) a)) (* weight (ldb (byte 8 shift) b)))) shift)))

(register-material-shader "Checker"
  (lambda (material u v rgb)
    (let ((n (field material "frequency" 8)))
      (if (evenp (+ (floor (* u n)) (floor (* v n)))) rgb (mix-rgb rgb 0 .45)))))

(defun texture-file (material)
  (let ((name (field material "texture" "")))
    (when (plusp (length name))
      (ignore-errors (resource:as name :image)))))

(defun stamp-dab (bytes size uv mark)
  (let* ((x (* size (loop for i below 3 sum (* (aref mark i) (aref uv (* 2 i))))))
         (y (* size (- 1 (loop for i below 3 sum (* (aref mark i) (aref uv (1+ (* 2 i))))))))
         (span (loop for i below 6 by 2 for j = (mod (+ i 2) 6)
                     maximize (abs (complex (- (aref uv i) (aref uv j)) (- (aref uv (1+ i)) (aref uv (1+ j)))))))
         (radius (max 1 (* (aref mark 3) size span)))
         (hard (if (= 8 (length mark)) (/ (aref mark 5) 100d0) 1))
         (flow (if (= 8 (length mark)) (/ (aref mark 6) 100d0) 1))
         (grain (if (= 8 (length mark)) (/ (aref mark 7) 100d0) 0)))
    (loop for j from (max 0 (floor (- y radius))) to (min (1- size) (ceiling (+ y radius)))
          do (loop for i from (max 0 (floor (- x radius))) to (min (1- size) (ceiling (+ x radius)))
                   for distance = (/ (abs (complex (- i x) (- j y))) radius)
                   when (<= distance 1)
                     do (let* ((at (* 4 (+ i (* size j))))
                               (a (* flow (min 1 (/ (- 1 distance) (max .0001 (- 1 hard))))
                                     (- 1 (* grain (mod (+ (* i .412) (* j .714)) 1))))))
                          (loop for k below 3 for shift in '(16 8 0)
                                do (setf (aref bytes (+ at k))
                                         (round (+ (* (- 1 a) (aref bytes (+ at k))) (* a (ldb (byte 8 shift) (aref mark 4))))))))))))

(defun bake-surface (asset &optional (size 256))
  "Bake UV-space brush marks, a texture resource and a trusted material shader
to RGBA bytes. Keep the source mesh and editable strokes unchanged."
  (check-type size (integer 1 1024))
  (let* ((artifact (field asset "artifact")) (material (field asset "material" (object)))
         (uvs (field artifact "cornerUV")) (marks (field artifact "marks"))
         (file (texture-file material)) (shader (field *material-shaders* (field material "shader")))
         (color (parse-integer (field material "color" "#ffffff") :start 1 :radix 16))
         (opacity (field material "opacity" 1)) (bytes (make-array (* 4 size size) :element-type '(unsigned-byte 8))))
    (multiple-value-bind (image w h) (when file (tex:png-octets file))
      (dotimes (j size)
        (dotimes (i size)
          (let* ((u (/ i (float size))) (v (/ j (float size))) (at (* 4 (+ i (* j size))))
                 (source (when image (* 4 (+ (floor (* u w)) (* w (floor (* v h)))))))
                 (rgb (if shader (funcall shader material u v color) color))
                 (alpha (* opacity (if image (/ (aref image (+ source 3)) 255d0) 1))))
            (loop for k below 3 for shift in '(16 8 0)
                  do (setf (aref bytes (+ at k))
                           (round (* (ldb (byte 8 shift) rgb) (if image (/ (aref image (+ source k)) 255d0) 1)))))
            (setf (aref bytes (+ at 3)) (if (> alpha (/ (aref #(0 8 2 10 12 4 14 6 3 11 1 9 15 7 13 5)
                                                                (+ (mod i 4) (* 4 (mod j 4)))) 16)) 255 0))))))
    (when (and uvs marks)
      (loop for uv across uvs for dabs across marks when (= 6 (length uv))
            do (loop for i from (1- (length dabs)) downto 0 do (stamp-dab bytes size uv (aref dabs i)))))
    (values bytes size size)))

(defun surface-shade (actor index color a b c)
  (let* ((asset (actor-asset actor)) (material (field asset "material" (object)))
         (colors (field (field asset "artifact") "colours")) (own (and colors (aref colors index)))
         (rough (field material "roughness" .55)) (metal (field material "metal" 0))
         (base (field material "color" "#ffffff")) (current (property actor "colour"))
         (emission (field material "emission" 0))
         (normal (lisp-graphics/shared/math:v3cross (map 'vector #'- b a) (map 'vector #'- c a)))
         (facing (min 1 (/ (abs (lisp-graphics/shared/math:v3dot normal #(-.35d0 .82d0 .45d0)))
                           (max 1d-8 (lisp-graphics/shared/math:v3len normal)))))
         (specular (* (+ .04 (* .9 metal)) (expt facing (+ 2 (* 48 (- 1 rough)))))))
    (loop for i in '(1 3 5)
          for channel = (geo::channel color i)
          for tint = (cond ((and own (plusp (length own))) (geo::channel own i))
                           ((equal current base) (geo::channel base i))
                           (t (geo::channel current i)))
          for relative = (/ tint (max .004 (geo::channel base i)))
          collect (min 3 (* relative (+ (* channel (+ (- 1 (* .38 metal)) specular)) emission))))))

(defun picture-of (actor)
  "The image name or authored asset drawn on ACTOR, or NIL."
  (when (geo::painted-asset actor) (return-from picture-of (actor-asset actor)))
  (let ((name (property actor "image")))
    (when (and name (string/= name ""))
      (let ((resource (ignore-errors (resource:named name))))
        (when (and resource (member :image (resource:makes (resource:name resource)))) (resource:name resource))))))
(defun plain-shapes (world)
  "The boxes of WORLD that have no picture."
  (let ((pictured (loop for actor in (world-actors world) when (picture-of actor) collect (actor-path actor))))
    (let ((boxes (if pictured (remove-if (lambda (box) (member (aref box 0) pictured :test #'equal)) (shapes world)) (shapes world)))
          (lighting (geo::lighting world)))
      (if lighting
          (loop for box in boxes for result = (copy-seq box)
                do (setf (aref result 8) (geo::tint (aref box 8) (funcall lighting (aref box 0) (subseq box 1 4))))
                collect result)
          boxes))))

(defun entry-stamp (name)
  (if (hash-table-p name)
      (let ((material (field name "material" (object))))
        (list (field name "artifactHash") (field *material-shaders* (field material "shader"))
              (when (texture-file material) (resource:revision (field material "texture")))))
      (ignore-errors (list (namestring (resource:as name :image)) (resource:revision name)))))
(defun read-layers (names)
  (let* ((read (loop for (name stamp) in names
                     collect (if (hash-table-p name)
                                 (multiple-value-bind (bytes width height) (bake-surface name)
                                   (list name stamp bytes width height 1 0))
                                 (multiple-value-bind (bytes width height) (tex:png-octets (first stamp))
                                   (multiple-value-bind (count fps) (resource:frames name) (list name stamp bytes width height count fps))))))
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
    (let* ((names (union (remove-duplicates (remove nil (mapcar #'picture-of (world-actors world)))) (remove-if #'hash-table-p (mapcar #'first (atlas-entries *atlas*)))))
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
  (let* ((points (mesh-points actor)) (artifact (field (actor-asset actor) "artifact")) (source (field artifact "positions")) (uvs (field artifact "cornerUV")) (indices (mesh-indices actor)) (repeat (if (plusp repeat) repeat 1)))
    (flet ((at (points i) (subseq points (* 3 i) (+ 3 (* 3 i)))))
      (loop for i below (length indices) by 3
            do (let* ((ids (loop for j below 3 collect (aref indices (+ i j)))) (local (mapcar (lambda (id) (at source id)) ids))
                      (u (map 'vector #'- (second local) (first local))) (v (map 'vector #'- (third local) (first local)))
                      (normal (vector (abs (- (* (aref u 1) (aref v 2)) (* (aref u 2) (aref v 1)))) (abs (- (* (aref u 2) (aref v 0)) (* (aref u 0) (aref v 2)))) (abs (- (* (aref u 0) (aref v 1)) (* (aref u 1) (aref v 0))))))
                      (axis (position (reduce #'max normal) normal)))
                 (apply emit (loop with uv = (and uvs (aref uvs (/ i 3))) for id in ids for p in local for k from 0 by 2
                                   collect (list (coerce (at points id) 'list)
                                                 (if (= 6 (length uv))
                                                     (list (aref uv k) (- 1 (aref uv (1+ k))))
                                                     (list (/ (aref p (if (= axis 0) 2 0)) repeat) (/ (- (aref p (if (= axis 1) 2 1))) repeat)))))))))))
(defun emit-pictures (world selected emit)
  "Call EMIT with the 20 numbers of each triangle with a picture. They are three XYZ
corners, three UV pairs, a tint, the selection mark and a texture layer. Return the count."
  (let ((n 0) (boxes nil) (atlas nil) (lighting nil))
    (dolist (actor (world-actors world) n)
      (let ((name (picture-of actor)))
        (when name
          (unless atlas (setf atlas (atlas-for world) lighting (geo::lighting world)))
          (let ((entry (assoc name (atlas-entries atlas))))
            (when entry
              (destructuring-bind (first count fps) (cddr entry)
                (let ((index -1) (colour (geo::tint (if (hash-table-p name) "#ffffff" (property actor "colour")) (geo::actor-light lighting actor))) (repeat (property actor "repeat")) (layer (+ first (mod (floor (* fps (world-clock world))) count))))
                  (flet ((face (a b c)
                           (incf n)
                           (apply emit (append (first a) (first b) (first c) (second a) (second b) (second c)
                                               (if (hash-table-p name) (surface-shade actor (incf index) colour (first a) (first b) (first c))
                                                   (list (geo::channel colour 1) (geo::channel colour 3) (geo::channel colour 5)))
                                               (list (geo::mark (actor-path actor) selected) layer)))))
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
