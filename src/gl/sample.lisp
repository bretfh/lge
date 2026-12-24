(defpackage #:lisp-graphics/gl/sample
  (:use #:cl)
  (:documentation "Keyframe channels, quaternion slerp, and the matrix
arithmetic a pose is composed of.

NOTHING IN THIS FILE ALLOCATES. It is the inner half of lisp-graphics/gl/skin's PALETTE,
which runs once per animated character per tick, and a tick that allocates is a
tick that eventually stops the world to collect. Everything is a flat
(simple-array single-float (*)) reached by index and every intermediate is a
declared single-float local, so SBCL keeps the lot in registers. Split out of
skin.lisp because the two are different subjects -- this one is arithmetic that
knows nothing about rigs, that one is a registry of declarations -- and because
together they were over the line limit.

A MATRIX HERE IS SIXTEEN FLOATS AT AN OFFSET IN A LONGER RUN, not the
16-element SIMPLE-VECTOR lisp-graphics/shared/math means. That is the one departure, and
it is the reason this file exists rather than calling M4MUL: SVREF answers a T,
so multiplying two of math's matrices boxes a float per element and a palette of
forty joints would cons about ten kilobytes a frame. Same convention otherwise
-- column-major, element (row R, column C) at (+ (* C 4) R), Y-up,
right-handed -- so a matrix written here is a matrix math.lisp can read once it
is copied into a vector.

A ROTATION IS A QUATERNION AND THERE IS NO QUATERNION TYPE. It is four floats,
(x y z w), at an offset, for the same reason a matrix is. SLERP is here rather
than in math.lisp because math.lisp has no quaternions at all and adding a
representation to a file every image compiles is a bigger decision than one
animation system should make on its own.")
  (:export #:channel #:channel-p #:channel-times #:channel-values #:channel-width
           #:q* #:from-scaled-angle-axis #:span #:slerp #:qslerp #:vec3 #:quat #:compose #:mul16 #:copy16))
(in-package #:lisp-graphics/gl/sample)

(defstruct (channel (:constructor channel (times values width)))
  "One animated quantity over time: WIDTH floats per keyframe, TIMES
non-decreasing, VALUES laid end to end. The declared array types are what let
every reader below stay unboxed."
  (times (make-array 0 :element-type 'single-float)
   :type (simple-array single-float (*)))
  (values (make-array 0 :element-type 'single-float)
   :type (simple-array single-float (*)))
  (width 3 :type fixnum))

(declaim (inline span slerp vec3 quat compose mul16 copy16))

(defun span (times now)
  "The keyframe at or before NOW, the one after it, and how far between the two
NOW lies. Clamped at both ends, so a caller never reads outside the array and a
time before the first keyframe holds the first rather than extrapolating
backwards off it."
  (declare (type (simple-array single-float (*)) times)
           (type single-float now)
           (optimize (speed 3) (safety 0)))
  (let ((n (length times)))
    (declare (type fixnum n))
    (cond ((or (<= n 1) (<= now (aref times 0))) (values 0 0 0.0))
          ((>= now (aref times (1- n))) (values (1- n) (1- n) 0.0))
          (t (let ((i 0))
               (declare (type fixnum i))
               (loop :while (and (< i (- n 2)) (<= (aref times (1+ i)) now))
                     :do (incf i))
               (let* ((t0 (aref times i))
                      (t1 (aref times (1+ i)))
                      (width (- t1 t0)))
                 (declare (type single-float t0 t1 width))
                 (values i (1+ i)
                         (if (> width 0.0) (/ (- now t0) width) 0.0))))))))

(defun slerp (x0 y0 z0 w0 x1 y1 z1 w1 amount out at)
  "The shorter arc from one quaternion to another, written into OUT at AT.

THE SIGN IS TAKEN BEFORE THE ANGLE. A quaternion and its negation are the same
rotation, so two keyframes that disagree about sign describe the same pair of
poses, and interpolating between them as written sends the limb three hundred
degrees round to arrive where it would have been anyway. Near-parallel
quaternions fall back to a normalised lerp, because the sines below divide by an
angle heading for zero."
  (declare (type single-float x0 y0 z0 w0 x1 y1 z1 w1 amount)
           (type (simple-array single-float (*)) out)
           (type fixnum at)
           (optimize (speed 3) (safety 0)))
  (let ((dot (+ (* x0 x1) (* y0 y1) (* z0 z1) (* w0 w1)))
        (bx x1) (by y1) (bz z1) (bw w1)
        (ka (- 1.0 amount))
        (kb amount))
    (declare (type single-float dot bx by bz bw ka kb))
    (when (< dot 0.0)
      (setf bx (- x1) by (- y1) bz (- z1) bw (- w1) dot (- dot)))
    (when (< dot 0.9995)
      (let* ((theta (acos (min 1.0 dot)))
             (s (sin theta)))
        (declare (type single-float theta s))
        (when (> s 1.0e-6)
          (setf ka (/ (sin (* ka theta)) s)
                kb (/ (sin (* kb theta)) s)))))
    (let* ((rx (+ (* x0 ka) (* bx kb)))
           (ry (+ (* y0 ka) (* by kb)))
           (rz (+ (* z0 ka) (* bz kb)))
           (rw (+ (* w0 ka) (* bw kb)))
           (len (sqrt (+ (* rx rx) (* ry ry) (* rz rz) (* rw rw))))
           (k (if (> len 1.0e-8) (/ 1.0 len) 1.0)))
      (declare (type single-float rx ry rz rw len k))
      (setf (aref out at) (* rx k)
            (aref out (+ at 1)) (* ry k)
            (aref out (+ at 2)) (* rz k)
            (aref out (+ at 3)) (* rw k))))
  out)

(defun vec3 (channel now out at fill)
  "CHANNEL at NOW, lerped, into OUT at AT. A channel that is not there answers
FILL three times: an absent translation is the origin and an absent scale is
one, and neither is a channel of zeroes."
  (declare (type (or null channel) channel)
           (type (simple-array single-float (*)) out)
           (type single-float now fill)
           (type fixnum at)
           (optimize (speed 3) (safety 0)))
  (if (null channel)
      (setf (aref out at) fill
            (aref out (+ at 1)) fill
            (aref out (+ at 2)) fill)
      (multiple-value-bind (i j amount) (span (channel-times channel) now)
        (declare (type fixnum i j) (type single-float amount))
        (let ((v (channel-values channel)))
          (dotimes (c 3)
            (declare (type fixnum c))
            (let ((a (aref v (+ (* i 3) c)))
                  (b (aref v (+ (* j 3) c))))
              (declare (type single-float a b))
              (setf (aref out (+ at c)) (+ a (* (- b a) amount)))))))))

(defun quat (channel now out at)
  "CHANNEL at NOW, slerped, into OUT at AT. A channel that is not there answers
the identity rotation."
  (declare (type (or null channel) channel)
           (type (simple-array single-float (*)) out)
           (type single-float now)
           (type fixnum at)
           (optimize (speed 3) (safety 0)))
  (if (null channel)
      (setf (aref out at) 0.0
            (aref out (+ at 1)) 0.0
            (aref out (+ at 2)) 0.0
            (aref out (+ at 3)) 1.0)
      (multiple-value-bind (i j amount) (span (channel-times channel) now)
        (declare (type fixnum i j) (type single-float amount))
        (let ((v (channel-values channel))
              (a (* i 4))
              (b (* j 4)))
          (declare (type fixnum a b))
          (slerp (aref v a) (aref v (+ a 1)) (aref v (+ a 2)) (aref v (+ a 3))
                 (aref v b) (aref v (+ b 1)) (aref v (+ b 2)) (aref v (+ b 3))
                 amount out at)))))

(defun compose (s out at)
  "The sampled transform in S -- translation at 0, quaternion at 3, scale at 7
-- as a column-major matrix in OUT at AT.

Translation times rotation times scale, in that order, which is the order every
authoring tool exports and the only one that keeps a non-uniform scale in the
joint's own frame. Rotation times scale the other way round shears every child
of a scaled joint, and the shear only shows up on the rigs that use non-uniform
scale at all, which is a bug that arrives months after the code."
  (declare (type (simple-array single-float (*)) s out)
           (type fixnum at)
           (optimize (speed 3) (safety 0)))
  (let* ((x (aref s 3)) (y (aref s 4)) (z (aref s 5)) (w (aref s 6))
         (sx (aref s 7)) (sy (aref s 8)) (sz (aref s 9))
         (xx (* x x)) (yy (* y y)) (zz (* z z))
         (xy (* x y)) (xz (* x z)) (yz (* y z))
         (wx (* w x)) (wy (* w y)) (wz (* w z)))
    (declare (type single-float x y z w sx sy sz xx yy zz xy xz yz wx wy wz))
    (setf (aref out (+ at 0)) (* sx (- 1.0 (* 2.0 (+ yy zz))))
          (aref out (+ at 1)) (* sx 2.0 (+ xy wz))
          (aref out (+ at 2)) (* sx 2.0 (- xz wy))
          (aref out (+ at 3)) 0.0
          (aref out (+ at 4)) (* sy 2.0 (- xy wz))
          (aref out (+ at 5)) (* sy (- 1.0 (* 2.0 (+ xx zz))))
          (aref out (+ at 6)) (* sy 2.0 (+ yz wx))
          (aref out (+ at 7)) 0.0
          (aref out (+ at 8)) (* sz 2.0 (+ xz wy))
          (aref out (+ at 9)) (* sz 2.0 (- yz wx))
          (aref out (+ at 10)) (* sz (- 1.0 (* 2.0 (+ xx yy))))
          (aref out (+ at 11)) 0.0
          (aref out (+ at 12)) (aref s 0)
          (aref out (+ at 13)) (aref s 1)
          (aref out (+ at 14)) (aref s 2)
          (aref out (+ at 15)) 1.0)))

(defun mul16 (a ai b bi out oi)
  "A at AI times B at BI into OUT at OI, all three column-major sixteens in flat
float runs. Applied to a column vector as A(B(v)), the same way round as
M4MUL. THE SIXTEEN WRITTEN MUST NOT OVERLAP EITHER SIXTEEN READ: the loop reads
A and B while it writes, so aliasing them silently feeds half a result back into
its own inputs."
  (declare (type (simple-array single-float (*)) a b out)
           (type fixnum ai bi oi)
           (optimize (speed 3) (safety 0)))
  (dotimes (c 4)
    (declare (type fixnum c))
    (let ((bc (+ bi (* c 4))))
      (declare (type fixnum bc))
      (dotimes (r 4)
        (declare (type fixnum r))
        (setf (aref out (+ oi (* c 4) r))
              (+ (* (aref a (+ ai r)) (aref b bc))
                 (* (aref a (+ ai 4 r)) (aref b (+ bc 1)))
                 (* (aref a (+ ai 8 r)) (aref b (+ bc 2)))
                 (* (aref a (+ ai 12 r)) (aref b (+ bc 3)))))))))

(defun copy16 (src si dst di)
  (declare (type (simple-array single-float (*)) src dst)
           (type fixnum si di)
           (optimize (speed 3) (safety 0)))
  (dotimes (i 16)
    (declare (type fixnum i))
    (setf (aref dst (+ di i)) (aref src (+ si i)))))

(defun qslerp (a b amount)
  "The shorter arc from quaternion A to quaternion B, as a fresh 4-element
SIMPLE-VECTOR of (x y z w). The readable form of SLERP, for a caller writing a
declaration or a test rather than running a tick."
  (let ((out (make-array 4 :element-type 'single-float :initial-element 0.0))
        (r (make-array 4)))
    (slerp (float (elt a 0) 1.0) (float (elt a 1) 1.0)
           (float (elt a 2) 1.0) (float (elt a 3) 1.0)
           (float (elt b 0) 1.0) (float (elt b 1) 1.0)
           (float (elt b 2) 1.0) (float (elt b 3) 1.0)
           (float amount 1.0) out 0)
    (dotimes (i 4 r) (setf (svref r i) (aref out i)))))

(defun q* (ax ay az aw bx by bz bw)
  "Return the quaternion product A times B as four values in XYZW order."
  (values (+ (* aw bx) (* ax bw) (* ay bz) (- (* az by)))
          (+ (* aw by) (- (* ax bz)) (* ay bw) (* az bx))
          (+ (* aw bz) (* ax by) (- (* ay bx)) (* az bw))
          (- (* aw bw) (* ax bx) (* ay by) (* az bz))))

(defun from-scaled-angle-axis (x y z)
  "Convert a rotation vector in radians to four quaternion components."
  (let* ((hx (* .5 x)) (hy (* .5 y)) (hz (* .5 z))
         (half (sqrt (+ (* hx hx) (* hy hy) (* hz hz)))))
    (if (< half 1.0e-8)
        (let ((n (sqrt (+ 1.0 (* hx hx) (* hy hy) (* hz hz)))))
          (values (/ hx n) (/ hy n) (/ hz n) (/ 1.0 n)))
        (let ((s (/ (sin half) half)))
          (values (* s hx) (* s hy) (* s hz) (cos half))))))
