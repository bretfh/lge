(defpackage #:lisp-graphics/scene/geometry
  (:use #:cl #:lisp-graphics/scene/document #:lisp-graphics/scene/play)
  (:local-nicknames (#:math #:lisp-graphics/shared/math))
  (:export #:sky-color #:scene-camera #:view-matrices #:emit-blocks #:emit-surfaces))
(in-package #:lisp-graphics/scene/geometry)

(defun enabled (world kind)
  (loop for a in (world-actors world)
        when (and (equal kind (actor-kind a)) (plusp (property a "on"))) collect a))

(defun scene-camera (world fallback)
  "Resolve the first enabled play camera through its parents, or use FALLBACK."
  (let ((a (first (enabled world "Camera"))))
    (if a
        (multiple-value-bind (x y z yaw) (position-of a)
          (vector x z (property a "span") yaw (* pi (/ (property a "tilt") 180)) y))
        fallback)))

(defun view-matrices (camera)
  "Return view, projection and eye for a scene camera vector of center X,
center Z, span, yaw and elevation in radians, and optional focus height.
The native player and wire encoder use the same projection and rows."
  (destructuring-bind (x z width yaw tilt &optional (height 1)) (coerce camera 'list)
    (let* ((h (/ width 3.2)) (w (/ width 2)) (r (* 60 (cos tilt)))
           (eye (math:v3 (+ x (* r (sin yaw))) (+ height (* 60 (sin tilt))) (+ z (* r (cos yaw))))))
      (values (math:m4look-at eye (math:v3 x height z) (math:v3 0 1 0))
              (math:m4ortho (- w) w (- h) h .05 400) eye))))

(defun mark (id selected)
  (if (and selected (or (equal id selected)
                        (and (> (length id) (length selected))
                             (char= #\/ (char id (length selected)))
                             (string= id selected :end1 (length selected)))))
      1 0))

(defun channel (colour i)
  (/ (parse-integer colour :start i :end (+ i 2) :radix 16) 255))

(defvar *fog-origin* nil)

(defun sky-color (world)
  "The first enabled sky's RGB colour, or NIL for the host's background."
  (let ((sky (first (enabled world "Sky"))))
    (when sky (parse-integer (property sky "colour") :start 1 :radix 16))))

(defun atmospheric-light (sky focus point rgb)
  (let* ((distance (sqrt (+ (expt (- (aref point 0) (aref focus 0)) 2)
                            (expt (- (aref point 2) (aref focus 1)) 2))))
         (fog (* (property sky "fog") (max 0 (min 1 (/ (- distance (property sky "start")) (property sky "distance"))))))
         (tint (property sky "colour")))
    (dotimes (i 3 rgb)
      (setf (aref rgb i) (* (- 1 fog) (aref rgb i))
            (aref rgb (+ i 3)) (* fog (channel tint (+ 1 (* i 2))))))))

(defun lighting (world)
  (let* ((lights (enabled world "Light")) (sky (first (enabled world "Sky")))
         (ambient (if sky (property sky "ambient") .6))
         (focus (and sky (or *fog-origin* (scene-camera world #(0 0))))))
    (when (or lights sky)
      (let ((boxes (when lights (lisp-graphics/scene/consumer::solids world))))
        (lambda (path point)
          (let ((rgb (vector ambient ambient ambient 0 0 0)))
            (dolist (light lights (if sky (atmospheric-light sky focus point rgb) rgb))
              (multiple-value-bind (x y z) (position-of light)
                (let* ((origin (vector x y z)) (distance (sqrt (loop for u across point for v across origin sum (expt (- u v) 2))))
                       (radius (property light "radius")))
                  (when (and (< distance radius)
                             (or (zerop (property light "shadows"))
                                 (null (nth-value 1 (lisp-graphics/scene/consumer:clear-distance world origin point :boxes boxes :ignore (list path))))))
                    (let ((power (* (property light "intensity") (expt (- 1 (/ distance radius)) 2))))
                      (dotimes (i 3)
                        (incf (aref rgb i) (* power (channel (property light "colour") (+ 1 (* 2 i)))))))))))))))))

(defun tint (colour light)
  (if light
      (format nil "#~{~2,'0X~}" (loop for k below 3 for i from 1 by 2
                                         collect (min 255 (round (* 255 (+ (* (aref light k) (channel colour i))
                                                                           (aref light (+ k 3))))))))
      colour))

(defun actor-light (lighting actor)
  (when lighting
    (multiple-value-bind (x y z) (position-of actor)
      (funcall lighting (actor-path actor) (vector x y z)))))

(defun emit-blocks (boxes selected emit &key grid sky)
  "Call EMIT with the 11 components of each block row. GRID puts the editing grid first.
SKY is an RGB integer that fills the background. Mark SELECTED and its descendants by path.
Return the number of rows."
  (when sky
    (funcall emit 0 0 0 1 1 1 0 (/ (ldb (byte 8 16) sky) 255) (/ (ldb (byte 8 8) sky) 255) (/ (ldb (byte 8 0) sky) 255) -2))
  (when grid (funcall emit 0 -.056 0 200 .1 200 0 .146 .178 .224 -1))
  (dolist (box boxes)
    (destructuring-bind (id x y z w h d yaw colour solid) (coerce box 'list)
      (declare (ignore solid))
      (funcall emit x y z w h d yaw (channel colour 1) (channel colour 3)
               (channel colour 5) (mark id selected))))
  (+ (if sky 1 0) (if grid 1 0) (length boxes)))

(defun painted-asset (actor)
  (let ((asset (actor-asset actor)))
    (when (and asset (equal "" (property actor "image"))
               (or (hash-table-p (field asset "material")) (field (field asset "artifact") "marks")))
      asset)))

(defun emit-surfaces (world selected emit)
  "Send each baked triangle to EMIT as three XYZ calls followed by one
RGB and selection call. Return the number of triangles."
  (let ((n 0) (lighting (lighting world)))
    (dolist (a (world-actors world) n)
      (when (or (smooth-ground-p a) (and (actor-asset a) (equal "" (property a "image")) (not (painted-asset a))))
        (multiple-value-bind (points indices colours)
            (if (smooth-ground-p a) (ground-surface a)
                (values (mesh-points a) (mesh-indices a) (field (field (actor-asset a) "artifact") "colours")))
          (let* ((own (property a "colour"))
               (mark (mark (actor-path a) selected)) (light (actor-light lighting a)))
          (loop for i below (length indices) by 3 do
            (incf n)
            (dotimes (j 3)
              (let ((p (* 3 (aref indices (+ i j)))))
                (funcall emit (aref points p) (aref points (+ p 1)) (aref points (+ p 2)))))
            (let ((colour (tint (if (or (null colours) (equal "" (aref colours (/ i 3)))) own (aref colours (/ i 3))) light)))
              (funcall emit (channel colour 1) (channel colour 3) (channel colour 5) mark)))))))))
