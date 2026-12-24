(require :asdf)
(asdf:load-system :lisp-graphics/browser)

(defpackage #:lisp-graphics/test/math
  (:use #:cl)
  (:local-nicknames (#:m #:lisp-graphics/shared/math)
                    (#:r #:lisp-graphics/shared/rnd)
                    (#:s #:lisp-graphics/shared/scalar)))
(in-package #:lisp-graphics/test/math)

(defvar *checks* 0)
(defvar *failures* 0)

(defparameter +eps+ 1.0e-5)

(defun fail (fmt &rest args)
  (incf *failures*)
  (format *error-output* "~&FAIL  ~?~%" fmt args))

(defmacro check (name form)
  `(progn (incf *checks*)
          (handler-case (unless ,form (fail "~a" ,name))
            (error (e) (fail "~a~%      ~a" ,name e)))))

(defun near (a b)
  (< (abs (- a b)) +eps+))

(defun m4-near (a b)
  (loop :for i :below 16 :always (near (svref a i) (svref b i))))

(defun v3-near (v x y z)
  (and (near (m:vx v) x) (near (m:vy v) y) (near (m:vz v) z)))

(defun clip-w (mm p)
  "The w a projection gives P, read off row 3. M4TRANSFORM-POINT deliberately
does not divide, so a test about NDC has to supply the divisor itself."
  (+ (* (m:m4ref mm 3 0) (m:vx p))
     (* (m:m4ref mm 3 1) (m:vy p))
     (* (m:m4ref mm 3 2) (m:vz p))
     (m:m4ref mm 3 3)))

(defun ndc (mm p)
  (let ((c (m:m4transform-point mm p))
        (w (clip-w mm p)))
    (m:v3 (/ (m:vx c) w) (/ (m:vy c) w) (/ (m:vz c) w))))

(defparameter +posed+
  (m:m4mul* (m:m4translation 1 2 3) (m:m4rotation-x 0.3) (m:m4scaling 2 3 4)))

(check "the identity is a left identity"
       (m4-near (m:m4mul (m:m4identity) +posed+) +posed+))

(check "the identity is a right identity"
       (m4-near (m:m4mul +posed+ (m:m4identity)) +posed+))

(check "a product with no arguments is the identity"
       (m4-near (m:m4mul*) (m:m4identity)))

(check "m4mul applies its rightmost argument first"
       (let* ((tr (m:m4translation 1 0 0))
              (rot (m:m4rotation-y (s:deg 90)))
              (p (m:v3 1 0 0))
              (composed (m:m4transform-point (m:m4mul rot tr) p))
              (stepwise (m:m4transform-point rot (m:m4transform-point tr p))))
         (v3-near composed (m:vx stepwise) (m:vy stepwise) (m:vz stepwise))))

(check "and the other order is a different answer"
       (let* ((tr (m:m4translation 1 0 0))
              (rot (m:m4rotation-y (s:deg 90)))
              (p (m:v3 1 0 0))
              (a (m:m4transform-point (m:m4mul rot tr) p))
              (b (m:m4transform-point (m:m4mul tr rot) p)))
         (not (v3-near a (m:vx b) (m:vy b) (m:vz b)))))

(check "m4mul* reduces left to right"
       (m4-near (m:m4mul* (m:m4translation 1 2 3) (m:m4rotation-x 0.3)
                          (m:m4scaling 2 3 4))
                (m:m4mul (m:m4mul (m:m4translation 1 2 3) (m:m4rotation-x 0.3))
                         (m:m4scaling 2 3 4))))

(check "a rigid inverse undoes a translate and rotate"
       (let ((mm (m:m4mul (m:m4translation 3 -2 7) (m:m4rotation-y 0.7))))
         (m4-near (m:m4mul (m:m4invert-rigid mm) mm) (m:m4identity))))

(check "and undoes it from the other side too"
       (let ((mm (m:m4mul (m:m4translation 3 -2 7) (m:m4rotation-y 0.7))))
         (m4-near (m:m4mul mm (m:m4invert-rigid mm)) (m:m4identity))))

(check "a rigid inverse of a compound rotation still round-trips"
       (let ((mm (m:m4mul* (m:m4translation -4 11 0.5)
                           (m:m4rotation-z 1.1)
                           (m:m4rotation-x -0.4))))
         (m4-near (m:m4mul (m:m4invert-rigid mm) mm) (m:m4identity))))

(check "transposing twice is doing nothing"
       (m4-near (m:m4transpose (m:m4transpose +posed+)) +posed+))

(check "m4ref reads the column-major index it documents"
       (let ((mm (m:m4translation 7 8 9)))
         (and (near (m:m4ref mm 0 3) 7.0)
              (near (m:m4ref mm 1 3) 8.0)
              (near (m:m4ref mm 2 3) 9.0)
              (near (svref mm 12) 7.0))))

(check "a translation moves a point by the translation"
       (v3-near (m:m4transform-point (m:m4translation 1 2 3) (m:v3 10 20 30))
                11.0 22.0 33.0))

(check "a translation does not move a direction"
       (v3-near (m:m4transform-dir (m:m4translation 1 2 3) (m:v3 10 20 30))
                10.0 20.0 30.0))

(check "the near plane lands at minus one and the far plane at plus one"
       (let ((proj (m:m4perspective (s:deg 60) 1.0 0.1 100.0)))
         (and (near (m:vz (ndc proj (m:v3 0 0 -0.1))) -1.0)
              (near (m:vz (ndc proj (m:v3 0 0 -100.0))) 1.0))))

(check "an off-axis point on the near plane stays inside the unit cube"
       (let* ((proj (m:m4perspective (s:deg 60) 1.6 0.1 100.0))
              (p (ndc proj (m:v3 0.02 0.01 -0.1))))
         (and (< (abs (m:vx p)) 1.0) (< (abs (m:vy p)) 1.0))))

(check "ortho round-trips the near corner"
       (let ((proj (m:m4ortho -10.0 10.0 -5.0 5.0 1.0 50.0)))
         (v3-near (ndc proj (m:v3 -10 -5 -1)) -1.0 -1.0 -1.0)))

(check "ortho round-trips the far corner"
       (let ((proj (m:m4ortho -10.0 10.0 -5.0 5.0 1.0 50.0)))
         (v3-near (ndc proj (m:v3 10 5 -50)) 1.0 1.0 1.0)))

(check "ortho puts the middle of the box at the origin"
       (let ((proj (m:m4ortho -10.0 10.0 -5.0 5.0 1.0 50.0)))
         (v3-near (ndc proj (m:v3 0 0 -25.5)) 0.0 0.0 0.0)))

(check "a zero vector normalises to plus Y and not to NaN"
       (v3-near (m:v3norm (m:v3 0 0 0)) 0.0 1.0 0.0))

(check "a normal is a unit vector"
       (near (m:v3len (m:v3norm (m:v3 3 -4 12))) 1.0))

(check "the cross product is right-handed"
       (v3-near (m:v3cross (m:v3 1 0 0) (m:v3 0 1 0)) 0.0 0.0 1.0))

(check "dot, length and distance agree with arithmetic"
       (and (near (m:v3dot (m:v3 1 2 3) (m:v3 4 -5 6)) 12.0)
            (near (m:v3len (m:v3 3 4 0)) 5.0)
            (near (m:v3dist (m:v3 1 0 0) (m:v3 4 4 0)) 5.0)))

(check "lerp arrives at both ends"
       (and (v3-near (m:v3lerp (m:v3 0 0 0) (m:v3 2 4 6) 0.0) 0.0 0.0 0.0)
            (v3-near (m:v3lerp (m:v3 0 0 0) (m:v3 2 4 6) 1.0) 2.0 4.0 6.0)
            (v3-near (m:v3lerp (m:v3 0 0 0) (m:v3 2 4 6) 0.5) 1.0 2.0 3.0)))

(check "looking down minus Z from the origin is the identity"
       (m4-near (m:m4look-at (m:v3 0 0 0) (m:v3 0 0 -1) (m:v3 0 1 0))
                (m:m4identity)))

(check "a view matrix puts the eye at the origin"
       (let ((view (m:m4look-at (m:v3 4 5 6) (m:v3 4 5 -1) (m:v3 0 1 0))))
         (v3-near (m:m4transform-point view (m:v3 4 5 6)) 0.0 0.0 0.0)))

(defparameter +identity-planes+ (m:frustum-planes (m:m4identity)))

(check "a frustum is twenty-four numbers and not six lists"
       (and (simple-vector-p +identity-planes+)
            (= 24 (length +identity-planes+))))

(check "plane-ref reads the flat layout it documents"
       (loop :for p :below 6
             :always (loop :for c :below 4
                           :always (eql (m:plane-ref +identity-planes+ p c)
                                        (svref +identity-planes+
                                               (+ (* p 4) c))))))

(check "every extracted plane has a unit normal"
       (let ((vp (m:m4mul (m:m4perspective (s:deg 70) 1.3 0.1 500.0)
                          (m:m4look-at (m:v3 1 2 3) (m:v3 0 0 0) (m:v3 0 1 0)))))
         (let ((planes (m:frustum-planes vp)))
           (loop :for p :below 6
                 :always (near (sqrt (+ (expt (m:plane-ref planes p 0) 2)
                                        (expt (m:plane-ref planes p 1) 2)
                                        (expt (m:plane-ref planes p 2) 2)))
                               1.0)))))

(check "an identity frustum accepts a box at the origin"
       (m:aabb-visible-p +identity-planes+ -0.5 -0.5 -0.5 0.5 0.5 0.5))

(check "an identity frustum rejects a box far behind the eye"
       (not (m:aabb-visible-p +identity-planes+ -0.5 -0.5 -100.0 0.5 0.5 -99.0)))

(check "an identity frustum rejects a box far off to the side"
       (not (m:aabb-visible-p +identity-planes+ 100.0 -0.5 -0.5 101.0 0.5 0.5)))

(defparameter +eye-planes+
  (m:frustum-planes
   (m:m4mul (m:m4perspective (s:deg 60) 1.0 0.1 100.0)
            (m:m4look-at (m:v3 0 0 0) (m:v3 0 0 -1) (m:v3 0 1 0)))))

(check "a real frustum accepts a box in front of the eye"
       (m:aabb-visible-p +eye-planes+ -1.0 -1.0 -11.0 1.0 1.0 -9.0))

(check "a real frustum rejects a box behind the eye"
       (not (m:aabb-visible-p +eye-planes+ -1.0 -1.0 9.0 1.0 1.0 11.0)))

(check "a real frustum rejects a box beyond the far plane"
       (not (m:aabb-visible-p +eye-planes+ -1.0 -1.0 -200.0 1.0 1.0 -199.0)))

(check "a real frustum rejects a box off to the side"
       (not (m:aabb-visible-p +eye-planes+ 100.0 -1.0 -11.0 102.0 1.0 -9.0)))

(check "a real frustum keeps a box that only straddles a plane"
       (m:aabb-visible-p +eye-planes+ -1.0 -1.0 -1.0 1.0 1.0 1.0))

(check "a box enclosing the whole frustum is kept"
       (m:aabb-visible-p +eye-planes+ -1000.0 -1000.0 -1000.0
                         1000.0 1000.0 1000.0))

(check "park-miller answers the documented sequence from seed one"
       (let ((g (r:make-rng 1)))
         (equal '(48271 182605794 1291394886 1914720637 2078669041)
                (loop :repeat 5 :collect (r:rnd-raw g)))))

(check "the ten thousandth draw is the published test vector"
       (let ((g (r:make-rng 1)))
         (loop :repeat 9999 :do (r:rnd-raw g))
         (= 399268537 (r:rnd-raw g))))

(check "two generators from one seed agree draw for draw"
       (let ((a (r:make-rng 987654))
             (b (r:make-rng 987654)))
         (loop :repeat 1000 :always (= (r:rnd-raw a) (r:rnd-raw b)))))

(check "a seed of zero lands inside the modulus"
       (let ((g (r:make-rng 0)))
         (and (< 0 (r:rng-state g)) (< (r:rng-state g) 2147483647))))

(check "a negative seed and a huge seed are both usable"
       (and (< 0 (r:rng-state (r:make-rng -77)) 2147483647)
            (< 0 (r:rng-state (r:make-rng 999999999999)) 2147483647)))

(check "a million draws never leave the range"
       (let ((g (r:make-rng 20260826)))
         (loop :repeat 1000000
               :always (let ((v (r:rnd-raw g)))
                         (and (<= 1 v) (<= v 2147483646))))))

(check "a million draws never leave the range from a second seed"
       (let ((g (r:make-rng 4321)))
         (loop :repeat 1000000
               :always (let ((v (r:rnd-raw g)))
                         (and (<= 1 v) (<= v 2147483646))))))

(check "rnd stays in the unit interval"
       (let ((g (r:make-rng 5150)))
         (loop :repeat 200000
               :always (let ((x (r:rnd g)))
                         (and (<= 0.0 x) (< x 1.0))))))

(check "rnd-int stays below its bound"
       (let ((g (r:make-rng 31337)))
         (loop :repeat 100000
               :always (let ((n (r:rnd-int g 17)))
                         (and (<= 0 n) (< n 17))))))

(check "rnd-int of one and of zero is zero"
       (let ((g (r:make-rng 8)))
         (and (zerop (r:rnd-int g 1)) (zerop (r:rnd-int g 0)))))

(check "rnd-range includes both ends"
       (let ((g (r:make-rng 616))
             (lo nil) (hi nil))
         (dotimes (i 10000)
           (let ((v (r:rnd-range g 3 7)))
             (when (= v 3) (setf lo t))
             (when (= v 7) (setf hi t))
             (when (or (< v 3) (> v 7)) (setf lo nil hi nil))))
         (and lo hi)))

(check "rnd-pick answers an element, and nothing from nothing"
       (let ((g (r:make-rng 5)))
         (and (member (r:rnd-pick g '(:a :b :c)) '(:a :b :c))
              (null (r:rnd-pick g '())))))

(check "rnd-chance is never and always at the ends"
       (let ((g (r:make-rng 99)))
         (and (loop :repeat 1000 :never (r:rnd-chance g 0.0))
              (loop :repeat 1000 :always (r:rnd-chance g 1.0)))))

(format t "~&~d checks, ~d failures~%" *checks* *failures*)
(sb-ext:exit :code (if (plusp *failures*) 1 0))
