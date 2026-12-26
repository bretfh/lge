(defpackage #:lisp-graphics/studio/picking
  (:use #:cl #:lisp-graphics/scene)
  (:export #:pick-figure #:mesh-depth #:figure-bounds)
  (:local-nicknames (#:s #:lisp-graphics/scene/display) (#:rig #:lisp-graphics/scene/rig)))
(in-package #:lisp-graphics/studio/picking)

(defun project-primitive (prim palette actor camera u v)
  "Project posed vertices into the view. Depth uses the same ray as block picking."
  (destructuring-bind (cx cz width yaw tilt) (coerce camera 'list)
    (declare (ignore width))
    (multiple-value-bind (x y z rotation) (position-of actor)
      (let* ((pos (lisp-graphics/gl/gltf:prim-positions prim))
             (joints (lisp-graphics/gl/gltf:prim-joints prim))
             (weights (lisp-graphics/gl/gltf:prim-weights prim))
             (out (make-array (length pos) :element-type 'double-float))
             (angle (- rotation yaw)) (scale (property actor "scale"))
             (c (* scale (cos angle))) (r (* scale (sin angle)))
             (h (cos tilt)) (k (sin tilt))
             (tx (- (* (- x cx) (cos yaw)) (* (- z cz) (sin yaw))))
             (tz (+ (* (- x cx) (sin yaw)) (* (- z cz) (cos yaw)))))
        (loop for i from 0 below (length pos) by 3 for j from 0 by 4 do
          (let ((a 0.0) (b 0.0) (d 0.0))
            (dotimes (q 4)
              (let ((weight (aref weights (+ j q))) (offset (* 16 (aref joints (+ j q)))))
                (when (plusp weight)
                  (flet ((row (axis)
                           (let ((p (+ offset axis)))
                             (* weight (+ (aref palette (+ p 12))
                                          (* (aref palette p) (aref pos i))
                                          (* (aref palette (+ p 4)) (aref pos (+ i 1)))
                                          (* (aref palette (+ p 8)) (aref pos (+ i 2))))))))
                    (incf a (row 0)) (incf b (row 1)) (incf d (row 2))))))
            (let ((ox (+ tx (* c a) (* r d))) (oy (+ (- y 1) (* scale b)))
                  (oz (+ tz (* c d) (* (- r) a))))
              (setf (aref out i) (float (- ox u) 1d0)
                    (aref out (+ i 1)) (float (- (* h oy) (* k oz) v) 1d0)
                    (aref out (+ i 2)) (float (- 60 (* k oy) (* h oz)) 1d0)))))
        out))))

(defun figure-bounds (g actor)
  "Return the posed center U, V, width and height in projected scene units.
Fit only the isolated primitive when mesh isolation is active."
  (let* ((palette (figure-palette actor (s:live-world g) (s:original g)))
         (review (s:review g)) (only (and (plusp (aref review 2)) (aref review 0)))
         (left most-positive-double-float) (bottom left) (right (- left)) (top right))
    (loop for piece across (rig:rig-parts (rig:rig-of actor)) for prim = (rig:part-prim piece)
          when (or (null only) (= (rig:part-index piece) only)) do
      (let ((points (project-primitive prim palette actor (s:camera g) 0 0)))
        (loop for index across (lisp-graphics/gl/gltf:prim-indices prim) for i = (* 3 index)
              for x = (aref points i) for y = (aref points (1+ i)) do
          (setf left (min left x) right (max right x) bottom (min bottom y) top (max top y)))))
    (unless (<= left right) (error "No visible figure to frame"))
    (values (/ (+ right left) 2) (/ (+ top bottom) 2) (- right left) (- top bottom))))

(defun triangle-depth (indices points limit)
  (declare (type (simple-array double-float (*)) points))
  (flet ((det (a b) (- (* (aref points a) (aref points (1+ b)))
                        (* (aref points b) (aref points (1+ a))))))
    (loop for i from 0 below (length indices) by 3
          for a = (* 3 (aref indices i)) for b = (* 3 (aref indices (1+ i)))
          for c = (* 3 (aref indices (+ 2 i)))
          for wa = (det b c) for wb = (det c a) for wc = (det a b)
          for area = (+ wa wb wc)
          when (and (> (abs area) 1d-15)
                    (or (and (>= wa 0) (>= wb 0) (>= wc 0))
                        (and (<= wa 0) (<= wb 0) (<= wc 0))))
            do (let ((depth (/ (+ (* wa (aref points (+ a 2))) (* wb (aref points (+ b 2)))
                                   (* wc (aref points (+ c 2)))) area)))
                 (when (< .05 depth limit) (setf limit depth))))
    limit))

(defun mesh-depth (a camera u v limit)
  "Intersect a screen ray with a generated mesh. Return the closest depth
below LIMIT, or LIMIT if no triangle is closer."
  (destructuring-bind (cx cz width yaw tilt) (coerce camera 'list)
    (declare (ignore width))
    (let ((p (mesh-points a)) (s (sin yaw)) (c (cos yaw)) (h (cos tilt)) (k (sin tilt)))
      (loop for i below (length p) by 3
            for x = (- (aref p i) cx) for y = (- (aref p (+ i 1)) 1) for z = (- (aref p (+ i 2)) cz)
            for depth = (+ (* s x) (* c z)) do
        (setf (aref p i) (- (* c x) (* s z) u)
              (aref p (+ i 1)) (- (* h y) (* k depth) v)
              (aref p (+ i 2)) (- 60 (* k y) (* h depth))))
      (triangle-depth (mesh-indices a) p limit))))

(defun pick-figure (g request)
  "Skin and test visible rig triangles against the current camera. REQUEST
supplies projected u, v and the closest existing depth limit. Return a
path, part index and name and depth, or an empty object when occluded."
  (let* ((world (s::live-world g)) (review (s::review g)) (answer (object))
         (u (field request "u")) (v (field request "v")) (best (field request "limit")))
    (unless (and (<= -250 u 250) (<= -250 v 250) (<= 0 best 400))
      (error "Invalid pick coordinates"))
    (dolist (a (rig:figures world))
      (let ((palette (or (cdr (assoc (actor-path a) lisp-graphics/studio/transport:*palettes* :test #'equal))
                         (figure-palette a world (s::original g))))
            (only (and (plusp (aref review 2)) (equal (actor-path a) (s::selection g))
                       (aref review 0))))
        (loop for piece across (rig:rig-parts (rig:rig-of a)) for part = (rig:part-index piece) for prim = (rig:part-prim piece)
              when (or (null only) (= part only)) do
          (let ((hit (triangle-depth (lisp-graphics/gl/gltf:prim-indices prim)
                                     (project-primitive prim palette a (s::camera g) u v) best)))
            (when (< hit best)
              (setf best hit answer (object "path" (actor-path a) "part" part "name" (rig:part-name piece) "depth" hit)))))))
    answer))
