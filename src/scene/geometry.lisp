(defpackage #:lisp-graphics/scene/geometry
  (:use #:cl #:lisp-graphics/scene/document #:lisp-graphics/scene/play)
  (:local-nicknames (#:math #:lisp-graphics/shared/math))
  (:export #:view-matrices #:emit-blocks #:emit-surfaces))
(in-package #:lisp-graphics/scene/geometry)

(defun view-matrices (camera)
  "Return view, projection and eye for a scene camera vector of center X,
center Z, span, yaw and elevation in radians.
The native player and wire encoder use the same projection and rows."
  (destructuring-bind (x z width yaw tilt) (coerce camera 'list)
    (let* ((h (/ width 3.2)) (w (/ width 2)) (r (* 60 (cos tilt)))
           (eye (math:v3 (+ x (* r (sin yaw))) (+ 1 (* 60 (sin tilt))) (+ z (* r (cos yaw))))))
      (values (math:m4look-at eye (math:v3 x 1 z) (math:v3 0 1 0))
              (math:m4ortho (- w) w (- h) h .05 400) eye))))

(defun mark (id selected)
  (if (and selected (or (equal id selected)
                        (and (> (length id) (length selected))
                             (char= #\/ (char id (length selected)))
                             (string= id selected :end1 (length selected)))))
      1 0))

(defun channel (colour i)
  (/ (parse-integer colour :start i :end (+ i 2) :radix 16) 255))

(defun emit-blocks (boxes selected emit)
  "Call EMIT with the 11 components of each block row, starting with the grid.
Mark SELECTED and its descendants by path. Return the number of rows."
  (funcall emit 0 -.056 0 200 .1 200 0 .146 .178 .224 -1)
  (dolist (box boxes)
    (destructuring-bind (id x y z w h d yaw colour solid) (coerce box 'list)
      (declare (ignore solid))
      (funcall emit x y z w h d yaw (channel colour 1) (channel colour 3)
               (channel colour 5) (mark id selected))))
  (1+ (length boxes)))

(defun emit-surfaces (world selected emit)
  "Send each baked triangle to EMIT as three XYZ calls followed by one
RGB and selection call. Return the number of triangles."
  (let ((n 0))
    (dolist (a (world-actors world) n)
      (when (and (actor-asset a) (equal "" (property a "image")))
        (let* ((points (mesh-points a)) (indices (mesh-indices a))
               (colours (field (field (actor-asset a) "artifact") "colours")) (own (property a "colour"))
               (mark (mark (actor-path a) selected)))
          (loop for i below (length indices) by 3 do
            (incf n)
            (dotimes (j 3)
              (let ((p (* 3 (aref indices (+ i j)))))
                (funcall emit (aref points p) (aref points (+ p 1)) (aref points (+ p 2)))))
            (let ((colour (if (or (null colours) (equal "" (aref colours (/ i 3)))) own (aref colours (/ i 3)))))
              (funcall emit (channel colour 1) (channel colour 3) (channel colour 5) mark))))))))
