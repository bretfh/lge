(defpackage #:lge2/client/gl
  (:use #:cl #:jscl/ffi)
  (:import-from #:lge2/client/js #:complain #:+true+ #:+false+ #:aget #:alen)
  (:import-from #:lge2/shared/scalar #:sin* #:cos*)
  (:export #:init #:context #:add-program #:use #:program-named
           #:viewport #:clear #:draw-quads #:constant #:set-1f #:set-2f
           #:shape-of #:+packed-per-instance+))
(in-package #:lge2/client/gl)

(defvar *gl* nil)
(defvar *constants* '())
(defvar *programs* '())
(defvar *locations* '())
(defvar *buffer* nil)
(defvar *vao* nil)
(defvar *in-use* nil)
(defvar *scratch* nil)

(defparameter +floats-per-vertex+ 5
  "x, y, r, g, b. Two triangles or one, no index buffer, nothing to keep in
step.")

(defparameter +packed-per-instance+ 4
  "x, y, angle, size -- four sixteen-bit numbers, as the wire carries them.")

(defparameter +quad+
  '((-0.5 . -0.5) (0.5 . -0.5) (0.5 . 0.5)
    (-0.5 . -0.5) (0.5 . 0.5) (-0.5 . 0.5))
  "Six corners in the order two triangles want them, around the centre.")

(defparameter +dart+
  '((1.0 . 0.0) (-0.7 . 0.55) (-0.7 . -0.55))
  "One triangle, nose along the angle. What something that is going somewhere
looks like, and a square is not.")

(defun shape-of (name)
  (cond ((null name) +quad+)
        ((string= name "dart") +dart+)
        (t +quad+)))

(defparameter +constant-names+
  '((:array-buffer . "ARRAY_BUFFER")
    (:dynamic-draw . "DYNAMIC_DRAW")
    (:triangles . "TRIANGLES")
    (:float . "FLOAT")
    (:blend . "BLEND")
    (:src-alpha . "SRC_ALPHA")
    (:one-minus-src-alpha . "ONE_MINUS_SRC_ALPHA")
    (:color-buffer-bit . "COLOR_BUFFER_BIT")
    (:vertex-shader . "VERTEX_SHADER")
    (:fragment-shader . "FRAGMENT_SHADER")
    (:compile-status . "COMPILE_STATUS")
    (:link-status . "LINK_STATUS")))

(defun constant (key)
  "A GL enum, read once at init.

On a WebGL2RenderingContext these are prototype getters, so reading one per draw
call is a property lookup through the prototype chain several times a frame for
a number that never changes."
  (let ((found (assoc key *constants*)))
    (if found (cdr found) (error "no gl constant named ~a" key))))

(defun context () *gl*)

(defun init (canvas &optional preserve)
  "A WebGL2 context.

PRESERVE keeps the drawing buffer after a frame, which costs a copy and is off
unless something means to read the canvas back. A harness reading it without
this gets a blank image and no error, because the buffer it is asking about was
handed to the compositor and cleared."
  (let* ((attrs (new #j:Object))
         (gl (progn (setf (oget attrs "antialias") +false+
                          (oget attrs "alpha") +false+
                          (oget attrs "depth") +false+
                          (oget attrs "preserveDrawingBuffer")
                          (if preserve +true+ +false+))
                    ((oget canvas "getContext") "webgl2" attrs))))
    (when (or (eq gl nil) (eq gl #j:null))
      (error "this browser would not give a webgl2 context"))
    (setf *gl* gl
          *constants* (mapcar (lambda (pair) (cons (car pair) (oget gl (cdr pair))))
                              +constant-names+)
          *programs* '()
          *locations* '()
          *in-use* nil)
    ((oget gl "enable") (constant :blend))
    ((oget gl "blendFunc") (constant :src-alpha) (constant :one-minus-src-alpha))
    (setf *vao* ((oget gl "createVertexArray"))
          *buffer* ((oget gl "createBuffer")))
    gl))

(defun %shader (kind source)
  (let ((gl *gl*)
        (shader nil))
    (setf shader ((oget gl "createShader") (constant kind)))
    ((oget gl "shaderSource") shader source)
    ((oget gl "compileShader") shader)
    (unless (clbool ((oget gl "getShaderParameter") shader (constant :compile-status)))
      (let ((log ((oget gl "getShaderInfoLog") shader)))
        ((oget gl "deleteShader") shader)
        (error "~a" log)))
    shader))

(defun add-program (name vertex fragment uniforms)
  "Compile and link a program the server described, and cache the location of
every uniform it declared.

The uniform list is the authority. getUniformLocation takes an array's element
and never the array, so a name left off resolves to nothing here and every write
to it later is dropped without a word."
  (let* ((gl *gl*)
         (vs (%shader :vertex-shader vertex))
         (fs (%shader :fragment-shader fragment))
         (handle ((oget gl "createProgram"))))
    ((oget gl "attachShader") handle vs)
    ((oget gl "attachShader") handle fs)
    ((oget gl "linkProgram") handle)
    (unless (clbool ((oget gl "getProgramParameter") handle (constant :link-status)))
      (error "~a" ((oget gl "getProgramInfoLog") handle)))
    (setf *programs* (cons (cons name handle)
                           (remove name *programs* :key #'car :test #'string=)))
    (dotimes (i (alen uniforms))
      (let ((uniform (aget uniforms i)))
        (setf *locations*
              (cons (cons (cons name (clstring uniform))
                          ((oget gl "getUniformLocation") handle uniform))
                    *locations*))))
    handle))

(defun program-named (name)
  (cdr (assoc name *programs* :test #'string=)))

(defun location (name uniform)
  (cdr (assoc (cons name uniform) *locations*
              :test (lambda (a b) (and (string= (car a) (car b))
                                       (string= (cdr a) (cdr b)))))))

(defun use (name)
  (unless (equal name *in-use*)
    (setf *in-use* name)
    ((oget *gl* "useProgram") (program-named name))))

(defun viewport (width height)
  ((oget *gl* "viewport") 0 0 width height))

(defun clear (r g b)
  ((oget *gl* "clearColor") r g b 1.0)
  ((oget *gl* "clear") (constant :color-buffer-bit)))

(defun set-2f (name uniform x y)
  (let ((where (location name uniform)))
    (when where ((oget *gl* "uniform2f") where x y))))

(defun set-1f (name uniform x)
  (let ((where (location name uniform)))
    (when where ((oget *gl* "uniform1f") where x))))

(defun %ensure-scratch (floats)
  (when (or (eq *scratch* nil)
            (< (alen *scratch*) floats))
    (setf *scratch* (new #j:Float32Array floats)))
  *scratch*)

(defun %corner (into at x y r g b)
  (setf (oget into at) x
        (oget into (+ at 1)) y
        (oget into (+ at 2)) r
        (oget into (+ at 3)) g
        (oget into (+ at 4)) b)
  (+ at +floats-per-vertex+))

(defun %expand (packed tints count shape width height)
  "Four sixteen-bit numbers and one packed colour a thing, into SHAPE's corners.

The wire carries one row per thing and the GPU wants triangles, and turning one
into the other is the client's whole job here. Sending vertices instead would be
three to six times the bytes to say the same thing, every frame.

Positions arrive quantised against the world's own size and are scaled back
here. Rotation is done here rather than in the vertex shader because the
alternative is an angle per vertex: the same arithmetic once per corner instead
of once per thing, plus the bytes to carry it."
  (let* ((corners (length shape))
         (verts (%ensure-scratch (* count corners +floats-per-vertex+)))
         (sx (/ width 65535.0))
         (sy (/ height 65535.0))
         (at 0))
    (dotimes (i count verts)
      (let* ((base (* i +packed-per-instance+))
             (x (* (aget packed base) sx))
             (y (* (aget packed (+ base 1)) sy))
             (angle (- (/ (aget packed (+ base 2)) 10430.0) 3.14159265))
             (size (aget packed (+ base 3)))
             (colour (aget tints i))
             (r (/ (logand (ash colour -16) 255) 255.0))
             (g (/ (logand (ash colour -8) 255) 255.0))
             (b (/ (logand colour 255) 255.0))
             (cs (* size (cos* angle)))
             (sn (* size (sin* angle))))
        (dolist (corner shape)
          (let ((lx (car corner))
                (ly (cdr corner)))
            (setf at (%corner verts at
                              (+ x (- (* lx cs) (* ly sn)))
                              (+ y (+ (* lx sn) (* ly cs)))
                              r g b))))))))

(defun draw-quads (name packed tints count width height &optional shape-name)
  (when (plusp count)
    (let* ((gl *gl*)
           (shape (shape-of shape-name))
           (corners (length shape))
           (verts (%expand packed tints count shape width height))
           (stride (* 4 +floats-per-vertex+)))
      (use name)
      (set-2f name "u_resolution" width height)
      ((oget gl "bindVertexArray") *vao*)
      ((oget gl "bindBuffer") (constant :array-buffer) *buffer*)
      ((oget gl "bufferData") (constant :array-buffer)
       ((oget verts "subarray") 0 (* count corners +floats-per-vertex+))
       (constant :dynamic-draw))
      ((oget gl "enableVertexAttribArray") 0)
      ((oget gl "vertexAttribPointer") 0 2 (constant :float) +false+ stride 0)
      ((oget gl "enableVertexAttribArray") 1)
      ((oget gl "vertexAttribPointer") 1 3 (constant :float) +false+ stride 8)
      ((oget gl "drawArrays") (constant :triangles) 0 (* count corners)))))
