(defpackage #:lisp-graphics/studio/picking
  (:use #:cl #:lisp-graphics/scene)
  (:export #:figure-bounds)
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

