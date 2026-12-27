(defpackage #:lisp-graphics/gl/turn
  (:use #:cl)
  (:local-nicknames (#:sample #:lisp-graphics/gl/sample))
  (:documentation "Rotation and vector arithmetic on separate numbers, for poses.")
  (:export #:q* #:q-inverse #:q-abs #:q-rotate #:scaled-angle-axis #:from-scaled-angle-axis #:angle-axis #:v- #:dot3 #:cross3 #:unit3 #:clamped-acos #:nlerp))
(in-package #:lisp-graphics/gl/turn)

(defun q* (ax ay az aw bx by bz bw)
  "The rotation B followed by A."
  (sample:q* ax ay az aw bx by bz bw))

(defun q-inverse (x y z w)
  "The rotation that undoes this one."
  (values (- x) (- y) (- z) w))

(defun q-abs (x y z w)
  "The same rotation written with W positive, the short way round."
  (if (minusp w) (values (- x) (- y) (- z) (- w)) (values x y z w)))

(defun q-rotate (qx qy qz qw vx vy vz)
  "Turn the vector V by the rotation Q."
  (let* ((tx (* 2.0 (- (* qy vz) (* qz vy))))
         (ty (* 2.0 (- (* qz vx) (* qx vz))))
         (tz (* 2.0 (- (* qx vy) (* qy vx)))))
    (values (+ vx (* qw tx) (- (* qy tz) (* qz ty)))
            (+ vy (* qw ty) (- (* qz tx) (* qx tz)))
            (+ vz (* qw tz) (- (* qx ty) (* qy tx))))))

(defun scaled-angle-axis (x y z w)
  "A rotation as an axis as long as its angle in radians."
  (let ((length (sqrt (+ (* x x) (* y y) (* z z)))))
    (if (< length 1.0e-8)
        (values (* 2.0 x) (* 2.0 y) (* 2.0 z))
        (let ((k (/ (* 2.0 (acos (max -1.0 (min 1.0 w)))) length)))
          (values (* k x) (* k y) (* k z))))))

(defun from-scaled-angle-axis (x y z)
  "The rotation about an axis as long as its angle in radians."
  (sample:from-scaled-angle-axis x y z))

(defun angle-axis (angle ax ay az)
  "The rotation by ANGLE radians about the unit axis A."
  (let ((s (sin (* .5 angle))))
    (values (* s ax) (* s ay) (* s az) (cos (* .5 angle)))))

(defun v- (ax ay az bx by bz)
  "The vector A minus B."
  (values (- ax bx) (- ay by) (- az bz)))

(defun dot3 (ax ay az bx by bz)
  "The dot product of A and B."
  (+ (* ax bx) (* ay by) (* az bz)))

(defun cross3 (ax ay az bx by bz)
  "The cross product of A and B."
  (values (- (* ay bz) (* az by)) (- (* az bx) (* ax bz)) (- (* ax by) (* ay bx))))

(defun unit3 (x y z)
  "The vector at length one, or zero if it has no length."
  (let ((l (sqrt (+ (* x x) (* y y) (* z z)))))
    (if (< l 1.0e-8) (values 0.0 0.0 0.0) (values (/ x l) (/ y l) (/ z l)))))

(defun clamped-acos (x)
  "ACOS of X held between -1 and 1."
  (acos (max -1.0 (min 1.0 x))))

(defun nlerp (ax ay az aw bx by bz bw s)
  "The rotation S of the way from A to B, the short way round."
  (let* ((sign (if (minusp (+ (* ax bx) (* ay by) (* az bz) (* aw bw))) -1.0 1.0))
         (x (+ (* (- 1.0 s) ax) (* s sign bx))) (y (+ (* (- 1.0 s) ay) (* s sign by)))
         (z (+ (* (- 1.0 s) az) (* s sign bz))) (w (+ (* (- 1.0 s) aw) (* s sign bw)))
         (l (sqrt (+ (* x x) (* y y) (* z z) (* w w)))))
    (values (/ x l) (/ y l) (/ z l) (/ w l))))
