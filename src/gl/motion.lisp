(defpackage #:lisp-graphics/gl/motion
  (:use #:cl #:lisp-graphics/gl/turn)
  (:local-nicknames (#:skin #:lisp-graphics/gl/skin) (#:sample #:lisp-graphics/gl/sample))
  (:documentation "Character animation at play time: change clips smoothly, layer an attack over
a walk, keep feet from sliding, put hands on weapons, and recoil. A pose is ten floats a joint.")
  (:export #:+joint-floats+ #:pose-buffer #:velocity-buffer
           #:sample-pose #:sample-velocity #:pose-palette
           #:inertializer #:make-inertializer #:inertializer-halflife
           #:inertializer-pose #:transition #:inertialize
           #:world-joint #:two-bone
           #:foot-lock #:make-foot-lock #:foot-lock-locked #:foot-lock-point #:foot-lock-update
           #:joint-mask #:blend-masked #:additive-delta #:apply-additive
           #:socket #:set-world-rotation #:reach
           #:spring #:make-spring #:spring-kick #:spring-update #:spring-x))
(in-package #:lisp-graphics/gl/motion)

(defconstant +joint-floats+ 10 "Floats per joint in a pose. Each joint stores translation, quaternion and scale in that order.")

(deftype floats () '(simple-array single-float (*)))

(defun pose-buffer (skeleton)
  "Allocate a writable single-float pose for SKELETON, ten values per joint.
Reuse the buffer across samples of clips with this skeleton."
  (make-array (* +joint-floats+ (skin:joint-count skeleton)) :element-type 'single-float :initial-element 0.0))

(defun velocity-buffer (skeleton)
  "Allocate a writable velocity for SKELETON, for SAMPLE-VELOCITY and TRANSITION."
  (make-array (* 6 (skin:joint-count skeleton)) :element-type 'single-float :initial-element 0.0))

(defun sample-pose (clip time out)
  "Sample an engine CLIP at TIME in seconds into OUT from POSE-BUFFER.
Write local translation, quaternion and scale for each joint and return OUT."
  (declare (type floats out))
  (let ((tracks (skin:tracks clip))
        (now (skin:seconds clip time)))
    (dotimes (j (skin:joint-count (skin:clip-skeleton clip)) out)
      (let ((track (svref tracks j))
            (at (* j +joint-floats+)))
        (sample:vec3 (and track (lisp-graphics/gl/skin::track-translate track)) now out at 0.0)
        (sample:quat (and track (lisp-graphics/gl/skin::track-rotate track)) now out (+ at 3))
        (sample:vec3 (and track (lisp-graphics/gl/skin::track-scale track)) now out (+ at 7) 1.0)))))

(defun sample-velocity (clip time dt out)
  "How fast each joint of CLIP moves and turns at TIME, measured over DT seconds, written into OUT."
  (declare (type floats out))
  (let* ((skeleton (skin:clip-skeleton clip))
         (n (skin:joint-count skeleton))
         (now (pose-buffer skeleton))
         (before (pose-buffer skeleton)))
    (sample-pose clip time now)
    (sample-pose clip (- time dt) before)
    (dotimes (j n out)
      (let ((a (* j +joint-floats+)) (v (* j 6)))
        (dotimes (c 3)
          (setf (aref out (+ v c)) (/ (- (aref now (+ a c)) (aref before (+ a c))) dt)))
        (multiple-value-bind (ix iy iz iw)
            (q-inverse (aref before (+ a 3)) (aref before (+ a 4)) (aref before (+ a 5)) (aref before (+ a 6)))
          (multiple-value-bind (x y z) (multiple-value-call #'scaled-angle-axis
                                         (multiple-value-call #'q-abs
                                           (q* (aref now (+ a 3)) (aref now (+ a 4)) (aref now (+ a 5)) (aref now (+ a 6))
                                               ix iy iz iw)))
            (setf (aref out (+ v 3)) (/ x dt) (aref out (+ v 4)) (/ y dt) (aref out (+ v 5)) (/ z dt))))))))

(defun pose-palette (skeleton pose out)
  "Compose POSE through SKELETON and apply inverse binds. Return OUT, a
single-float buffer of sixteen values per joint suitable for skinning."
  (declare (type floats pose out))
  (let ((n (skin:joint-count skeleton))
        (parents (skin:parents skeleton))
        (binds (skin:binds skeleton))
        (local (make-array 16 :element-type 'single-float :initial-element 0.0))
        (work (make-array 16 :element-type 'single-float :initial-element 0.0))
        (s (make-array 10 :element-type 'single-float :initial-element 0.0)))
    (declare (dynamic-extent local work s))
    (dotimes (j n)
      (let ((at (* j 16)) (parent (aref parents j)))
        (replace s pose :start2 (* j +joint-floats+) :end2 (* (1+ j) +joint-floats+))
        (sample:compose s local 0)
        (if (minusp parent)
            (sample:copy16 local 0 out at)
            (sample:mul16 out (* parent 16) local 0 out at))))
    (dotimes (j n out)
      (let ((at (* j 16)))
        (sample:mul16 out at binds at work 0)
        (sample:copy16 work 0 out at)))))

(defstruct (inertializer (:constructor %make-inertializer))
  "Pose history and decaying offsets for a single figure changing animation clips."
  skeleton (halflife .1) pose velocity previous position-offset velocity-offset rotation-offset spin-offset started)
(setf (documentation 'inertializer-halflife 'function) "Damping half-life in seconds for the offsets introduced by TRANSITION."
      (documentation 'inertializer-pose 'function) "Smoothed local pose buffer, reused on every call to INERTIALIZE.")

(defun make-inertializer (skeleton &key (halflife .1))
  "What a figure of SKELETON needs to change clips smoothly. HALFLIFE is how many seconds halve the difference."
  (let ((n (skin:joint-count skeleton)))
    (flet ((floats (k) (make-array (* k n) :element-type 'single-float :initial-element 0.0)))
      (let ((rotations (floats 4)))
        (dotimes (j n) (setf (aref rotations (+ 3 (* 4 j))) 1.0))
        (%make-inertializer :skeleton skeleton :halflife (float halflife 1.0)
                            :pose (pose-buffer skeleton) :velocity (velocity-buffer skeleton)
                            :previous (pose-buffer skeleton)
                            :position-offset (floats 3) :velocity-offset (floats 3)
                            :rotation-offset rotations :spin-offset (floats 3))))))

(defun transition (in pose velocity)
  "Call once when the clip changes, with the new clip's POSE and VELOCITY. INERTIALIZE then hides the jump."
  (declare (type floats pose velocity))
  (when (inertializer-started in)
    (let ((out (inertializer-pose in)) (out-velocity (inertializer-velocity in))
          (po (inertializer-position-offset in)) (vo (inertializer-velocity-offset in))
          (ro (inertializer-rotation-offset in)) (so (inertializer-spin-offset in)))
      (dotimes (j (skin:joint-count (inertializer-skeleton in)))
        (let ((a (* j +joint-floats+)) (v (* j 6)) (three (* j 3)) (four (* j 4)))
          (dotimes (c 3)
            (setf (aref po (+ three c)) (- (aref out (+ a c)) (aref pose (+ a c)))
                  (aref vo (+ three c)) (- (aref out-velocity (+ v c)) (aref velocity (+ v c)))
                  (aref so (+ three c)) (- (aref out-velocity (+ v 3 c)) (aref velocity (+ v 3 c)))))
          (multiple-value-bind (x y z w)
              (multiple-value-call #'q-abs
                (multiple-value-call #'q*
                  (values (aref out (+ a 3)) (aref out (+ a 4)) (aref out (+ a 5)) (aref out (+ a 6)))
                  (q-inverse (aref pose (+ a 3)) (aref pose (+ a 4)) (aref pose (+ a 5)) (aref pose (+ a 6)))))
            (setf (aref ro four) x (aref ro (+ four 1)) y (aref ro (+ four 2)) z (aref ro (+ four 3)) w))))))
  in)

(defun decay (x v halflife dt)
  (let* ((y (/ (* 2.0 (log 2.0)) (+ halflife 1.0e-5)))
         (j1 (+ v (* x y)))
         (e (exp (- (* y dt)))))
    (values (* e (+ x (* j1 dt)))
            (* e (- v (* j1 y dt))))))

(defun inertialize (in pose dt)
  "Call every frame with the current clip's POSE. Return the smoothed pose to draw, which IN owns."
  (declare (type floats pose))
  (let* ((out (inertializer-pose in)) (previous (inertializer-previous in))
         (out-velocity (inertializer-velocity in))
         (po (inertializer-position-offset in)) (vo (inertializer-velocity-offset in))
         (ro (inertializer-rotation-offset in)) (so (inertializer-spin-offset in))
         (halflife (inertializer-halflife in))
         (started (inertializer-started in)))
    (replace previous out)
    (dotimes (j (skin:joint-count (inertializer-skeleton in)))
      (let ((a (* j +joint-floats+)) (three (* j 3)) (four (* j 4)))
        (dotimes (c 3)
          (multiple-value-bind (x v) (decay (aref po (+ three c)) (aref vo (+ three c)) halflife dt)
            (setf (aref po (+ three c)) x (aref vo (+ three c)) v)
            (setf (aref out (+ a c)) (+ (aref pose (+ a c)) x))))
        (multiple-value-bind (rx ry rz)
            (scaled-angle-axis (aref ro four) (aref ro (+ four 1)) (aref ro (+ four 2)) (aref ro (+ four 3)))
          (let ((angles (list rx ry rz)))
            (dotimes (c 3)
              (multiple-value-bind (x v) (decay (nth c angles) (aref so (+ three c)) halflife dt)
                (setf (nth c angles) x (aref so (+ three c)) v)))
            (multiple-value-bind (x y z w) (apply #'from-scaled-angle-axis angles)
              (setf (aref ro four) x (aref ro (+ four 1)) y (aref ro (+ four 2)) z (aref ro (+ four 3)) w)
              (multiple-value-bind (qx qy qz qw)
                  (q* x y z w (aref pose (+ a 3)) (aref pose (+ a 4)) (aref pose (+ a 5)) (aref pose (+ a 6)))
                (setf (aref out (+ a 3)) qx (aref out (+ a 4)) qy (aref out (+ a 5)) qz (aref out (+ a 6)) qw)))))
        (dotimes (c 3) (setf (aref out (+ a 7 c)) (aref pose (+ a 7 c))))))
    (when (and started (plusp dt))
      (dotimes (j (skin:joint-count (inertializer-skeleton in)))
        (let ((a (* j +joint-floats+)) (v (* j 6)))
          (dotimes (c 3)
            (setf (aref out-velocity (+ v c)) (/ (- (aref out (+ a c)) (aref previous (+ a c))) dt)))
          (multiple-value-bind (x y z)
              (multiple-value-call #'scaled-angle-axis
                (multiple-value-call #'q-abs
                  (multiple-value-call #'q*
                    (values (aref out (+ a 3)) (aref out (+ a 4)) (aref out (+ a 5)) (aref out (+ a 6)))
                    (q-inverse (aref previous (+ a 3)) (aref previous (+ a 4)) (aref previous (+ a 5)) (aref previous (+ a 6))))))
            (setf (aref out-velocity (+ v 3)) (/ x dt) (aref out-velocity (+ v 4)) (/ y dt)
                  (aref out-velocity (+ v 5)) (/ z dt))))))
    (setf (inertializer-started in) t)
    out))

(defun local-rotation (pose j)
  (let ((a (* j +joint-floats+)))
    (values (aref pose (+ a 3)) (aref pose (+ a 4)) (aref pose (+ a 5)) (aref pose (+ a 6)))))

(defun world-joint (skeleton pose j)
  "Position X, Y, Z and rotation quaternion of joint J in the figure's own space."
  (let ((parents (skin:parents skeleton)) (chain '()))
    (loop for k = j then (aref parents k) until (minusp k) do (push k chain))
    (let ((qx 0.0) (qy 0.0) (qz 0.0) (qw 1.0) (px 0.0) (py 0.0) (pz 0.0))
      (dolist (k chain)
        (let ((a (* k +joint-floats+)))
          (multiple-value-bind (tx ty tz)
              (q-rotate qx qy qz qw (aref pose a) (aref pose (+ a 1)) (aref pose (+ a 2)))
            (setf px (+ px tx) py (+ py ty) pz (+ pz tz)))
          (multiple-value-setq (qx qy qz qw)
            (multiple-value-call #'q* (values qx qy qz qw) (local-rotation pose k)))))
      (values px py pz qx qy qz qw))))

(defun set-local-rotation (pose j x y z w)
  (let ((a (* j +joint-floats+)))
    (setf (aref pose (+ a 3)) x (aref pose (+ a 4)) y (aref pose (+ a 5)) z (aref pose (+ a 6)) w)))

(defun two-bone (skeleton pose root mid end tx ty tz px py pz &key (slack 1.0e-3))
  "Bend an arm or leg in POSE so joint END reaches TX, TY, TZ. PX, PY, PZ is a point the knee or elbow aims at if the limb is straight."
  (multiple-value-bind (ax ay az rqx rqy rqz rqw) (world-joint skeleton pose root)
    (multiple-value-bind (bx by bz mqx mqy mqz mqw) (world-joint skeleton pose mid)
      (multiple-value-bind (cx cy cz) (world-joint skeleton pose end)
        (let* ((parent (aref (skin:parents skeleton) root))
               (lab (sqrt (dot3 (- bx ax) (- by ay) (- bz az) (- bx ax) (- by ay) (- bz az))))
               (lcb (sqrt (dot3 (- bx cx) (- by cy) (- bz cz) (- bx cx) (- by cy) (- bz cz))))
               (reach (max 1.0e-6 (- (+ lab lcb) slack))))
          (multiple-value-bind (dx dy dz) (v- tx ty tz ax ay az)
            (let* ((length (sqrt (dot3 dx dy dz dx dy dz)))
                   (k (if (> length reach) (/ reach length) 1.0))
                   (tx (+ ax (* k dx))) (ty (+ ay (* k dy))) (tz (+ az (* k dz)))
                   (lat (min reach (* k length))))
              (multiple-value-bind (ux uy uz) (multiple-value-call #'unit3 (v- cx cy cz ax ay az))
                (multiple-value-bind (rx ry rz)
                    (multiple-value-bind (bend-x bend-y bend-z)
                        (multiple-value-call #'unit3
                          (multiple-value-call #'cross3 (values ux uy uz) (v- bx by bz ax ay az)))
                      (if (> (dot3 bend-x bend-y bend-z bend-x bend-y bend-z) .5)
                          (values bend-x bend-y bend-z)
                          (multiple-value-call #'unit3
                            (multiple-value-call #'cross3 (values ux uy uz) (v- px py pz ax ay az)))))
                  (multiple-value-bind (bax bay baz) (multiple-value-call #'unit3 (v- bx by bz ax ay az))
                    (multiple-value-bind (abx aby abz) (multiple-value-call #'unit3 (v- ax ay az bx by bz))
                      (multiple-value-bind (cbx cby cbz) (multiple-value-call #'unit3 (v- cx cy cz bx by bz))
                        (let* ((ac-ab-0 (clamped-acos (dot3 ux uy uz bax bay baz)))
                               (ba-bc-0 (clamped-acos (dot3 abx aby abz cbx cby cbz)))
                               (ac-ab-1 (clamped-acos (/ (- (* lcb lcb) (* lab lab) (* lat lat))
                                                         (min -1.0e-8 (* -2.0 lab lat)))))
                               (ba-bc-1 (clamped-acos (/ (- (* lat lat) (* lab lab) (* lcb lcb))
                                                         (min -1.0e-8 (* -2.0 lab lcb))))))
                          (multiple-value-bind (r0x r0y r0z r0w) (angle-axis (- ac-ab-1 ac-ab-0) rx ry rz)
                            (multiple-value-bind (r1x r1y r1z r1w) (angle-axis (- ba-bc-1 ba-bc-0) rx ry rz)
                              (multiple-value-bind (tux tuy tuz) (multiple-value-call #'unit3 (v- tx ty tz ax ay az))
                                (multiple-value-bind (r2x r2y r2z r2w)
                                    (multiple-value-bind (nx ny nz)
                                        (multiple-value-call #'unit3 (cross3 ux uy uz tux tuy tuz))
                                      (angle-axis (clamped-acos (dot3 ux uy uz tux tuy tuz)) nx ny nz))
                                  (multiple-value-bind (gx gy gz gw)
                                      (if (minusp parent)
                                          (values 0.0 0.0 0.0 1.0)
                                          (multiple-value-bind (p0 p1 p2 qx qy qz qw) (world-joint skeleton pose parent)
                                            (declare (ignore p0 p1 p2))
                                            (values qx qy qz qw)))
                                    (multiple-value-call #'set-local-rotation pose root
                                      (multiple-value-call #'q*
                                        (q-inverse gx gy gz gw)
                                        (multiple-value-call #'q* (values r2x r2y r2z r2w)
                                          (q* r0x r0y r0z r0w rqx rqy rqz rqw))))
                                    (multiple-value-call #'set-local-rotation pose mid
                                      (multiple-value-call #'q*
                                        (q-inverse rqx rqy rqz rqw)
                                        (q* r1x r1y r1z r1w mqx mqy mqz mqw)))
                                    pose))))))))))))))))))

(defstruct (foot-lock (:constructor %make-foot-lock))
  "Contact and smoothing state for one foot as it plants and lifts."
  (halflife .1) (radius .2) (height 0.0)
  state locked (point (vector 0.0 0.0 0.0)) (target (vector 0.0 0.0 0.0))
  (position (vector 0.0 0.0 0.0)) (velocity (vector 0.0 0.0 0.0))
  (offset (vector 0.0 0.0 0.0)) (offset-velocity (vector 0.0 0.0 0.0)))
(setf (documentation 'foot-lock-locked 'function) "Whether the foot is currently anchored to its planted point."
      (documentation 'foot-lock-point 'function) "Anchor vector (X Y Z) set at contact, with Y fixed to the configured ground height.")

(defun make-foot-lock (x y z &key (halflife .1) (radius .2) (height y))
  "Keep one foot from sliding. Past RADIUS from where it was planted it lets go."
  (%make-foot-lock :halflife (float halflife 1.0) :radius (float radius 1.0) :height (float height 1.0)
                   :point (vector x y z) :target (vector x y z) :position (vector x y z)))

(defun foot-lock-update (lock x y z contact dt)
  "Give the animated foot X, Y, Z and whether it touches the ground. Return where to put it, for TWO-BONE."
  (let* ((input (vector x y z))
         (target (foot-lock-target lock))
         (input-velocity (map 'vector (lambda (a b) (/ (- a b) (+ dt 1.0e-8))) input target))
         (offset (foot-lock-offset lock)) (offset-velocity (foot-lock-offset-velocity lock))
         (position (foot-lock-position lock)) (velocity (foot-lock-velocity lock))
         (point (foot-lock-point lock)))
    (setf (foot-lock-target lock) input)
    (dotimes (c 3)
      (multiple-value-bind (o v) (decay (aref offset c) (aref offset-velocity c) (foot-lock-halflife lock) dt)
        (setf (aref offset c) o (aref offset-velocity c) v))
      (setf (aref position c) (+ (if (foot-lock-locked lock) (aref point c) (aref input c)) (aref offset c))
            (aref velocity c) (+ (if (foot-lock-locked lock) 0.0 (aref input-velocity c)) (aref offset-velocity c))))
    (let ((unlock (and (foot-lock-locked lock)
                       (> (sqrt (loop for c below 3 sum (expt (- (aref point c) (aref input c)) 2)))
                          (foot-lock-radius lock)))))
      (cond ((and contact (not (foot-lock-state lock)))
             (setf (foot-lock-locked lock) t
                   (foot-lock-point lock) (vector (aref position 0) (foot-lock-height lock) (aref position 2)))
             (dotimes (c 3)
               (setf (aref offset c) (- (+ (aref input c) (aref offset c)) (aref (foot-lock-point lock) c))
                     (aref offset-velocity c) (+ (aref input-velocity c) (aref offset-velocity c)))))
            ((or unlock (and (foot-lock-locked lock) (foot-lock-state lock) (not contact)))
             (setf (foot-lock-locked lock) nil)
             (dotimes (c 3)
               (setf (aref offset c) (- (+ (aref point c) (aref offset c)) (aref input c))
                     (aref offset-velocity c) (- (aref offset-velocity c) (aref input-velocity c)))))))
    (setf (foot-lock-state lock) contact)
    (values (aref position 0) (aref position 1) (aref position 2))))

(defun joint-mask (skeleton roots &key (weight 1.0) (mask (make-array (skin:joint-count skeleton) :element-type 'single-float :initial-element 0.0)))
  "A weight per joint, WEIGHT for ROOTS and everything under them. Mask the spine for an attack over moving legs."
  (let ((names (skin:joints skeleton)) (parents (skin:parents skeleton)))
    (dotimes (j (skin:joint-count skeleton) mask)
      (when (loop for k = j then (aref parents k) until (minusp k)
                  thereis (member (aref names k) roots :test #'string=))
        (setf (aref mask j) (float weight 1.0))))))

(defun blend-masked (base overlay mask out)
  "Mix OVERLAY over BASE by MASK into OUT, such as an attack or a cast on a figure that keeps walking."
  (declare (type floats base overlay mask out))
  (dotimes (j (length mask) out)
    (let ((a (* j +joint-floats+)) (s (aref mask j)))
      (dolist (c '(0 1 2 7 8 9))
        (setf (aref out (+ a c)) (+ (* (- 1.0 s) (aref base (+ a c))) (* s (aref overlay (+ a c))))))
      (multiple-value-call #'set-local-rotation out j
        (multiple-value-call #'nlerp (local-rotation base j) (local-rotation overlay j) s)))))

(defun additive-delta (pose reference out)
  "What POSE adds to REFERENCE, written into OUT for APPLY-ADDITIVE. For leaning, breathing and flinching."
  (declare (type floats pose reference out))
  (dotimes (j (floor (length pose) +joint-floats+) out)
    (let ((a (* j +joint-floats+)))
      (dotimes (c 3)
        (setf (aref out (+ a c)) (- (aref pose (+ a c)) (aref reference (+ a c)))
              (aref out (+ a 7 c)) (/ (aref pose (+ a 7 c)) (if (zerop (aref reference (+ a 7 c))) 1.0 (aref reference (+ a 7 c))))))
      (multiple-value-call #'set-local-rotation out j
        (multiple-value-call #'q-abs
          (multiple-value-call #'q* (multiple-value-call #'q-inverse (local-rotation reference j)) (local-rotation pose j)))))))

(defun apply-additive (base delta mask out &key (weight 1.0))
  "Add DELTA to BASE where MASK allows, scaled by WEIGHT, into OUT."
  (declare (type floats base delta mask out))
  (dotimes (j (length mask) out)
    (let ((a (* j +joint-floats+)) (s (* weight (aref mask j))))
      (dotimes (c 3)
        (setf (aref out (+ a c)) (+ (aref base (+ a c)) (* s (aref delta (+ a c))))
              (aref out (+ a 7 c)) (* (aref base (+ a 7 c)) (+ 1.0 (* s (- (aref delta (+ a 7 c)) 1.0))))))
      (multiple-value-call #'set-local-rotation out j
        (multiple-value-call #'q* (local-rotation base j)
          (multiple-value-call #'nlerp (values 0.0 0.0 0.0 1.0) (local-rotation delta j) s))))))

(defun socket (skeleton pose j ox oy oz &optional (rx 0.0) (ry 0.0) (rz 0.0) (rw 1.0))
  "Where something held by joint J stands: position and rotation of the offset OX, OY, OZ from it."
  (multiple-value-bind (px py pz qx qy qz qw) (world-joint skeleton pose j)
    (multiple-value-bind (dx dy dz) (q-rotate qx qy qz qw ox oy oz)
      (multiple-value-call #'values (+ px dx) (+ py dy) (+ pz dz) (q* qx qy qz qw rx ry rz rw)))))

(defun set-world-rotation (skeleton pose j x y z w)
  "Turn joint J of POSE to a rotation given in the figure's own space."
  (let ((parent (aref (skin:parents skeleton) j)))
    (multiple-value-call #'set-local-rotation pose j
      (if (minusp parent)
          (values x y z w)
          (multiple-value-bind (p0 p1 p2 qx qy qz qw) (world-joint skeleton pose parent)
            (declare (ignore p0 p1 p2))
            (multiple-value-call #'q* (q-inverse qx qy qz qw) (values x y z w)))))
    pose))

(defun reach (skeleton pose root mid end tx ty tz qx qy qz qw px py pz)
  "Put a hand on a point and turn it to a rotation, as TWO-BONE and SET-WORLD-ROTATION do. For grips."
  (two-bone skeleton pose root mid end tx ty tz px py pz :slack 0.0)
  (set-world-rotation skeleton pose end qx qy qz qw))

(defstruct (spring (:constructor make-spring (&key (halflife .08))))
  "A damped three-axis offset and velocity for recoil or sway."
  (halflife .08) (x (vector 0.0 0.0 0.0)) (v (vector 0.0 0.0 0.0)))
(setf (documentation 'make-spring 'function) "Create a spring at rest with a damping HALFLIFE in seconds."
      (documentation 'spring-x 'function) "Current three-component offset vector, updated in place by SPRING-UPDATE.")

(defun spring-kick (spring vx vy vz)
  "Push SPRING by a velocity, as a shot or a blow does."
  (let ((v (spring-v spring)))
    (incf (aref v 0) vx) (incf (aref v 1) vy) (incf (aref v 2) vz)
    spring))

(defun spring-update (spring dt)
  "Advance SPRING by DT and return its X, Y, Z offset as it settles back to rest."
  (let ((x (spring-x spring)) (v (spring-v spring)))
    (dotimes (c 3)
      (multiple-value-bind (nx nv) (decay (aref x c) (aref v c) (spring-halflife spring) dt)
        (setf (aref x c) nx (aref v c) nv)))
    (values (aref x 0) (aref x 1) (aref x 2))))
