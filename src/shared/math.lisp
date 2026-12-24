(defpackage #:lisp-graphics/shared/math
  (:use #:cl)
  (:import-from #:lisp-graphics/shared/scalar #:sin* #:cos* #:tan* #:flo)
  (:documentation "Vectors, 4x4 matrices, and the frustum test, compiled into
both images.

A MATRIX IS A 16-ELEMENT SIMPLE-VECTOR, COLUMN-MAJOR: element (row R, column C)
lives at index (+ (* C 4) R). A vector is a 3-element SIMPLE-VECTOR. A frustum
is a 24-element SIMPLE-VECTOR, six planes of (a b c d) laid end to end. One
representation, flat, reached through an index expression, everywhere in this
file. Nothing here is a list, because everything here is read in a loop.

Not (simple-array single-float (16)). JSCL 0.8.2's MAKE-ARRAY upgrades the
element type and then stores everything in an ordinary JS array regardless, so
the float declaration buys nothing on the client and costs a divergence between
the two images. Matrices narrow to 32 bits in the single Float32Array copy at
upload, which is where the narrowing belongs.

Column-major because that is the layout uniformMatrix4fv wants with transpose
false, so nothing is rearranged on the way out. Row-major would cost a transpose
per upload, on the main thread, every frame, to buy nothing but a more familiar
index expression.

The world is Y-UP and right-handed. Yaw 0 faces -Z, so forward is
(-sin yaw, -cos yaw). These are carried unchanged from horror-lge because its
GLSL already agrees with them, and a convention converted at the shader boundary
is a conversion nobody remembers is there.

:IMPORT-FROM and not :LOCAL-NICKNAMES. JSCL 0.8.2's DEFPACKAGE dispatches its
options with ECASE and has no :LOCAL-NICKNAMES clause, so a nickname in a file
that reaches the client is not ignored, it is an error at compile time. Every
file under src/shared is bound by this. For the same reason nothing here calls
SIN, COS, TAN or FLOAT: JSCL exports those symbols and defines none of them.

The vector operations are INLINED ON THE SERVER, for the reason
LISP-GRAPHICS/SHARED/SCALAR:FLO is: these are the innermost functions in any generator
built on this engine, and a call that conses a three-element vector should not
also cost a call frame.")
  (:export #:v3 #:vx #:vy #:vz
           #:v3+ #:v3- #:v3neg #:v3scale #:v3dot #:v3cross #:v3len #:v3dist
           #:v3norm #:v3lerp
           #:m4 #:m4ref #:m4identity #:m4copy #:m4mul #:m4mul*
           #:m4translation #:m4scaling
           #:m4rotation-x #:m4rotation-y #:m4rotation-z
           #:m4perspective #:m4ortho #:m4look-at #:m4transpose #:m4invert-rigid
           #:m4transform-point #:m4transform-dir
           #:frustum-planes #:plane-ref #:aabb-visible-p))

(in-package #:lisp-graphics/shared/math)

#-jscl-target
(declaim (inline v3 v3+ v3- v3neg v3scale v3dot v3cross v3len v3dist))

(defun v3 (x y z)
  (vector (flo x) (flo y) (flo z)))

(declaim (inline vx vy vz))
(defun vx (v) (svref v 0))
(defun vy (v) (svref v 1))
(defun vz (v) (svref v 2))

(defun v3+ (a b)
  (v3 (+ (vx a) (vx b)) (+ (vy a) (vy b)) (+ (vz a) (vz b))))

(defun v3- (a b)
  (v3 (- (vx a) (vx b)) (- (vy a) (vy b)) (- (vz a) (vz b))))

(defun v3neg (a)
  (v3 (- (vx a)) (- (vy a)) (- (vz a))))

(defun v3scale (a k)
  (v3 (* (vx a) k) (* (vy a) k) (* (vz a) k)))

(defun v3dot (a b)
  (+ (* (vx a) (vx b)) (* (vy a) (vy b)) (* (vz a) (vz b))))

(defun v3cross (a b)
  "A cross B, right-handed: X cross Y answers +Z. The handedness is not a
detail. It decides which way M4LOOK-AT's side vector points, and a left-handed
cross here turns every camera inside out."
  (v3 (- (* (vy a) (vz b)) (* (vz a) (vy b)))
      (- (* (vz a) (vx b)) (* (vx a) (vz b)))
      (- (* (vx a) (vy b)) (* (vy a) (vx b)))))

(defun v3len (a)
  (sqrt (v3dot a a)))

(defun v3dist (a b)
  (v3len (v3- a b)))

(defun v3norm (a)
  "A unit vector along A. A ZERO VECTOR NORMALISES TO +Y RATHER THAN TO NaN: a
degenerate normal that points somewhere is a shading artefact, and one that is
NaN is a hole in the depth buffer."
  (let ((l (v3len a)))
    (if (< l 1.0e-8)
        (v3 0 1 0)
        (v3scale a (/ 1.0 l)))))

(defun v3lerp (a b amount)
  (v3+ a (v3scale (v3- b a) amount)))

(defun m4 ()
  (make-array 16 :initial-element 0.0))

(declaim (inline m4ref))
(defun m4ref (m row col)
  "Element (ROW, COL) of M. The storage is column-major, so this is the only
place the layout is written down and every other function goes through it."
  (svref m (+ (* col 4) row)))

(defun m4identity ()
  (let ((m (m4)))
    (setf (svref m 0) 1.0 (svref m 5) 1.0 (svref m 10) 1.0 (svref m 15) 1.0)
    m))

(defun m4copy (m)
  (let ((r (m4)))
    (dotimes (i 16 r) (setf (svref r i) (svref m i)))))

(defun m4mul (a b)
  "A*B, APPLIED TO A COLUMN VECTOR AS A(B(v)) -- so the rightmost argument is the
transform that happens first. Reversing this is the bug that looks like the
model is orbiting the world instead of spinning in place."
  (let ((r (m4)))
    (dotimes (c 4 r)
      (dotimes (row 4)
        (setf (svref r (+ (* c 4) row))
              (+ (* (m4ref a row 0) (m4ref b 0 c))
                 (* (m4ref a row 1) (m4ref b 1 c))
                 (* (m4ref a row 2) (m4ref b 2 c))
                 (* (m4ref a row 3) (m4ref b 3 c))))))))

(defun m4mul* (&rest ms)
  "The product of MS, left to right, and the identity when given nothing."
  (if (null ms)
      (m4identity)
      (reduce #'m4mul ms)))

(defun m4translation (x y z)
  (let ((m (m4identity)))
    (setf (svref m 12) (flo x)
          (svref m 13) (flo y)
          (svref m 14) (flo z))
    m))

(defun m4scaling (x y z)
  (let ((m (m4)))
    (setf (svref m 0) (flo x)
          (svref m 5) (flo y)
          (svref m 10) (flo z)
          (svref m 15) 1.0)
    m))

(defun m4rotation-x (radians)
  (let ((m (m4identity)) (c (cos* radians)) (sn (sin* radians)))
    (setf (svref m 5) c (svref m 6) sn
          (svref m 9) (- sn) (svref m 10) c)
    m))

(defun m4rotation-y (radians)
  (let ((m (m4identity)) (c (cos* radians)) (sn (sin* radians)))
    (setf (svref m 0) c (svref m 2) (- sn)
          (svref m 8) sn (svref m 10) c)
    m))

(defun m4rotation-z (radians)
  (let ((m (m4identity)) (c (cos* radians)) (sn (sin* radians)))
    (setf (svref m 0) c (svref m 1) sn
          (svref m 4) (- sn) (svref m 5) c)
    m))

(defun m4perspective (fovy-radians aspect near far)
  "Right-handed perspective onto GL's -1..1 clip depth. A point on the near
plane leaves this with an NDC z of -1 and one on the far plane with +1, after
the divide by w, and w is -z in eye space."
  (let ((m (m4))
        (f (/ 1.0 (tan* (/ fovy-radians 2.0)))))
    (setf (svref m 0) (/ f aspect)
          (svref m 5) f
          (svref m 10) (/ (+ far near) (- near far))
          (svref m 11) -1.0
          (svref m 14) (/ (* 2.0 far near) (- near far)))
    m))

(defun m4ortho (left right bottom top near far)
  "Right-handed orthographic onto GL's -1..1 clip depth, mapping the box from
LEFT BOTTOM -NEAR to RIGHT TOP -FAR onto the unit cube.

THIS IS WHAT MAKES A 2D GAME A CASE OF THIS ENGINE RATHER THAN AN EXCEPTION TO
IT. A sprite game gets the same camera, the same matrix stack, the same shader
path and the same frustum cull as everything else; the only thing it changes is
which projection it asks for. Without this the 2D path would be a second
renderer, and a second renderer is a second set of bugs."
  (let ((m (m4))
        (rl (- right left))
        (tb (- top bottom))
        (fn (- far near)))
    (setf (svref m 0) (/ 2.0 rl)
          (svref m 5) (/ 2.0 tb)
          (svref m 10) (/ -2.0 fn)
          (svref m 12) (- (/ (+ right left) rl))
          (svref m 13) (- (/ (+ top bottom) tb))
          (svref m 14) (- (/ (+ far near) fn))
          (svref m 15) 1.0)
    m))

(defun m4look-at (eye center up)
  (let* ((f (v3norm (v3- center eye)))
         (s (v3norm (v3cross f up)))
         (u (v3cross s f))
         (m (m4)))
    (setf (svref m 0) (vx s) (svref m 4) (vy s) (svref m 8)  (vz s)
          (svref m 1) (vx u) (svref m 5) (vy u) (svref m 9)  (vz u)
          (svref m 2) (- (vx f)) (svref m 6) (- (vy f)) (svref m 10) (- (vz f))
          (svref m 12) (- (v3dot s eye))
          (svref m 13) (- (v3dot u eye))
          (svref m 14) (v3dot f eye)
          (svref m 15) 1.0)
    m))

(defun m4transpose (m)
  (let ((r (m4)))
    (dotimes (c 4 r)
      (dotimes (row 4)
        (setf (svref r (+ (* row 4) c)) (m4ref m row c))))))

(defun m4invert-rigid (m)
  "The inverse of a matrix that is only rotation and translation. The camera is
built from M4LOOK-AT and M4TRANSLATION and nothing else, so the general inverse
is never needed, and the general inverse is where the numerical trouble is."
  (let ((r (m4identity))
        (tx (svref m 12)) (ty (svref m 13)) (tz (svref m 14)))
    (dotimes (c 3)
      (dotimes (row 3)
        (setf (svref r (+ (* row 4) c)) (m4ref m row c))))
    (setf (svref r 12)
          (- (+ (* (m4ref m 0 0) tx) (* (m4ref m 1 0) ty) (* (m4ref m 2 0) tz)))
          (svref r 13)
          (- (+ (* (m4ref m 0 1) tx) (* (m4ref m 1 1) ty) (* (m4ref m 2 1) tz)))
          (svref r 14)
          (- (+ (* (m4ref m 0 2) tx) (* (m4ref m 1 2) ty) (* (m4ref m 2 2) tz))))
    r))

(defun m4transform-point (m p)
  "M applied to P as a point, with the translation column and without the
perspective divide. A projection matrix wants the divide, so a caller
projecting rather than posing has to read row 3 for w itself."
  (v3 (+ (* (m4ref m 0 0) (vx p)) (* (m4ref m 0 1) (vy p))
         (* (m4ref m 0 2) (vz p)) (m4ref m 0 3))
      (+ (* (m4ref m 1 0) (vx p)) (* (m4ref m 1 1) (vy p))
         (* (m4ref m 1 2) (vz p)) (m4ref m 1 3))
      (+ (* (m4ref m 2 0) (vx p)) (* (m4ref m 2 1) (vy p))
         (* (m4ref m 2 2) (vz p)) (m4ref m 2 3))))

(defun m4transform-dir (m d)
  "As M4TRANSFORM-POINT without the translation column, for normals and rays."
  (v3 (+ (* (m4ref m 0 0) (vx d)) (* (m4ref m 0 1) (vy d))
         (* (m4ref m 0 2) (vz d)))
      (+ (* (m4ref m 1 0) (vx d)) (* (m4ref m 1 1) (vy d))
         (* (m4ref m 1 2) (vz d)))
      (+ (* (m4ref m 2 0) (vx d)) (* (m4ref m 2 1) (vy d))
         (* (m4ref m 2 2) (vz d)))))

(defparameter +plane-rows+
  '((0 1.0) (0 -1.0) (1 1.0) (1 -1.0) (2 1.0) (2 -1.0))
  "The Gribb-Hartmann row combinations, in the order left right bottom top near
far. Each entry is the row to combine with row 3 and the sign to combine it
with: left is row3 plus row0, right is row3 minus row0, and so on down.")

(defun frustum-planes (vp)
  "The six clipping planes of the view-projection matrix VP, as a 24-ELEMENT
SIMPLE-VECTOR of six (a b c d) laid end to end, in the order left right bottom
top near far.

Flat and not a list of lists. The planes are built once a frame and read once
per candidate box, so the shape has to be cheap to read and may be expensive to
build; a list of lists would put a pointer chase inside the loop that runs
thousands of times to save nothing in the part that runs once. It is also the
same commitment the rest of this file makes, and it leaves the door open to
declaring the type and reaching an element without boxing.

Each plane is normalised by the length of its (a b c), so a*x + b*y + c*z + d is
a signed distance in world units and a caller can use it for a fog band or an
LOD ring rather than only for a yes or no. A row combination whose normal is
degenerate is left unscaled instead of divided by zero.

Inside is a value of zero or more, which is the clip-space test -w <= x <= w
rewritten as a plane."
  (let ((planes (make-array 24 :initial-element 0.0))
        (i 0))
    (dolist (spec +plane-rows+ planes)
      (let* ((row (first spec))
             (sign (second spec))
             (a (+ (m4ref vp 3 0) (* sign (m4ref vp row 0))))
             (b (+ (m4ref vp 3 1) (* sign (m4ref vp row 1))))
             (c (+ (m4ref vp 3 2) (* sign (m4ref vp row 2))))
             (d (+ (m4ref vp 3 3) (* sign (m4ref vp row 3))))
             (l (sqrt (+ (* a a) (* b b) (* c c))))
             (k (if (< l 1.0e-8) 1.0 (/ 1.0 l))))
        (setf (svref planes i) (* a k)
              (svref planes (+ i 1)) (* b k)
              (svref planes (+ i 2)) (* c k)
              (svref planes (+ i 3)) (* d k)
              i (+ i 4))))))

(declaim (inline plane-ref))
(defun plane-ref (planes plane component)
  "Component COMPONENT of plane PLANE, numbering a b c d as 0 1 2 3. The one
place the flat layout of FRUSTUM-PLANES is written down, the way M4REF is for a
matrix."
  (svref planes (+ (* plane 4) component)))

(defun aabb-visible-p (planes x0 y0 z0 x1 y1 z1)
  "Whether the axis-aligned box from X0 Y0 Z0 to X1 Y1 Z1 might be inside
PLANES. The conservative positive-vertex test: for each plane take the single
corner furthest along the plane normal, and if even that corner is behind the
plane then the whole box is, so reject it. False negatives are impossible and
false positives happen at the corners of the frustum, which is the trade every
renderer makes -- drawing a box that turned out to be invisible costs a draw,
skipping one that was visible costs a hole in the picture.

THIS RUNS SERVER-SIDE ON SBCL, WHICH IS THE WHOLE REASON IT EXISTS. horror-lge
deliberately does not frustum-cull, and its reason was that six planes against
eight corners per chunk, in JSCL, on the main thread, to reject maybe two more
boxes out of twenty, would cost more than the draws it saves. That constraint is
about JSCL and about the main thread and neither applies here. On the server the
test runs before anything is put on the wire, so what it saves is not a draw
call but a frame's worth of bytes and the client-side work of unpacking them,
and against that a few multiplies per box is free."
  (let ((i 0))
    (dotimes (n 6 t)
      (let* ((a (svref planes i))
             (b (svref planes (+ i 1)))
             (c (svref planes (+ i 2)))
             (d (svref planes (+ i 3)))
             (px (if (> a 0.0) x1 x0))
             (py (if (> b 0.0) y1 y0))
             (pz (if (> c 0.0) z1 z0)))
        (when (< (+ (* a px) (* b py) (* c pz) d) 0.0)
          (return nil))
        (setf i (+ i 4))))))
