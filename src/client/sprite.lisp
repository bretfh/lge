(defpackage #:lisp-graphics/client/sprite
  (:use #:cl #+jscl-target #:jscl/ffi)
  #+jscl-target (:import-from #:lisp-graphics/client/js #:+false+ #:aget #:alen)
  #+jscl-target (:import-from #:lisp-graphics/client/gl #:context #:constant #:use #:set-2f)
  (:import-from #:lisp-graphics/shared/scalar #:sin* #:cos* #:+pi+ #:+angle-scale+)
  (:documentation "The sprite path: packed rows in, triangles out, one draw call.

KEPT WHOLE AND KEPT APART. This is the 2D path the engine started as, and the
general one subsumes it -- six corners uploaded once and a twelve byte instance
row is the same picture through DEFLAYOUT and DRAW-INSTANCED, with the expansion
below done by the card instead of here. It stays because two shipped examples
run on it and because a rewrite of a working path is not a phase's worth of
value; it moved out of gl.lisp because a file about a GL context should not also
be a file about quads.

Its own vertex array and buffer, made on first use rather than at context
creation, so a game that never draws a sprite never allocates them.")
  (:export #+jscl-target #:draw-quads #:expand #:shape-of #:+packed-per-instance+))
(in-package #:lisp-graphics/client/sprite)

#+jscl-target
(defvar *buffer* nil)
#+jscl-target
(defvar *vao* nil)
(defvar *scratch* nil)

#+jscl-target
(defun %ready ()
  (let ((gl (context)))
    (unless *vao*
      (setf *vao* ((oget gl "createVertexArray"))
            *buffer* ((oget gl "createBuffer"))))
    gl))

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

#-jscl-target
(defun %ensure-scratch (floats)
  (when (or (null *scratch*) (< (length *scratch*) floats))
    (setf *scratch* (make-array floats :element-type 'single-float)))
  *scratch*)

#-jscl-target
(defmacro aget (array index)
  (list 'aref array index))

#-jscl-target
(defmacro oget (array index)
  (list 'aref array index))

#+jscl-target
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
             (angle (- (/ (aget packed (+ base 2)) +angle-scale+) +pi+))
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

(defun expand (packed tints count width height &optional shape-name)
  "Return the reusable vertex buffer for COUNT sprites. Consume it before
the next call. A quad uses thirty floats and a dart uses fifteen."
  (%expand packed tints count (shape-of shape-name) width height))

#+jscl-target
(defun draw-quads (name packed tints count width height &optional shape-name)
  (when (plusp count)
    (let* ((gl (%ready))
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
