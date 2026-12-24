(defpackage #:lisp-graphics/shared/scalar
  (:use #:cl)
  (:documentation "Scalar maths, and the only package allowed to name the JS
side. Every file the client loads calls SIN* and never SIN, because JSCL 0.8.2
exports SIN, COS, TAN, ASIN, ACOS and ATAN and defines none of them: the symbols
are in its toplevel list and the bootstrapped jscl.js contains no Math.sin at
all. The star is not shadowing CL -- this package still uses it -- and it greps.

The trap with no shim: JSCL has no numeric tower, so (/ 1 2) is 1/2 on the
server and 0.5 on the client. Divide by a float literal, or do not divide.

No :LOCAL-NICKNAMES here or in any file the client loads: JSCL's DEFPACKAGE
dispatches its options with ECASE, so a nickname is a compile error.")
  (:export #:+pi+ #:+tau+ #:+angle-scale+
           #:sin* #:cos* #:tan* #:asin* #:acos* #:atan* #:atan2* #:flo
           #:deg #:rad #:clamp #:lerp #:approach #:wrap-angle #:smoothstep))
(in-package #:lisp-graphics/shared/scalar)

(defconstant +pi+ 3.14159265358979323846264338327950288
  "Written out because JSCL's PI is in the same exported-but-undefined list as
the trig functions.")

(defconstant +tau+ (* 2 +pi+))

(defconstant +angle-scale+ 10430.0
  "Sprite angle units per radian in a packed unsigned 16-bit row.")

#-jscl-target (declaim (inline flo))
(defun flo (x)
  "X as a float. JSCL defines FLOATP and does not define FLOAT at all, so
(float x 1.0) in shared code is an undefined-function error in the browser and
nowhere else. It is also a no-op there: every JSCL number is already a double.

INLINE ON THE SERVER, AND THE READER CONDITIONAL IS NOT CAUTION FOR ITS OWN
SAKE. Every vector operation in LISP-GRAPHICS/SHARED/MATH calls this three times, so
an out-of-line call here is three calls per V3 -- measured at four and a half
per cent of horror-v2's whole generator. On the client it is already the
identity and JSCL 0.8.2 is not asked to have an opinion about DECLAIM INLINE."
  #+jscl-target x
  #-jscl-target (float x 1.0))

(defun sin* (x)
  #+jscl-target (#j:Math:sin x)
  #-jscl-target (sin x))

(defun cos* (x)
  #+jscl-target (#j:Math:cos x)
  #-jscl-target (cos x))

(defun tan* (x)
  #+jscl-target (#j:Math:tan x)
  #-jscl-target (tan x))

(defun asin* (x)
  #+jscl-target (#j:Math:asin x)
  #-jscl-target (asin x))

(defun acos* (x)
  #+jscl-target (#j:Math:acos x)
  #-jscl-target (acos x))

(defun atan* (x)
  #+jscl-target (#j:Math:atan x)
  #-jscl-target (atan x))

(defun atan2* (y x)
  "Two-argument arctangent. Spelled separately from ATAN* because JS has two
functions where CL has one optional argument, and a shim dispatching on arity
would hide which one a caller meant."
  #+jscl-target (#j:Math:atan2 y x)
  #-jscl-target (atan y x))

(defun deg (degrees)
  "Radians from DEGREES. Everything said about an angle out loud is said in
degrees; radians exist only inside the trig call."
  (/ (* degrees +pi+) 180.0))

(defun rad (radians)
  (/ (* radians 180.0) +pi+))

(defun clamp (x lo hi)
  (cond ((< x lo) lo)
        ((> x hi) hi)
        (t x)))

(defun lerp (a b amount)
  (+ a (* (- b a) amount)))

(defun approach (current target delta)
  "Move CURRENT toward TARGET by at most DELTA, for anything that should not
snap: a head bob, a crouch, a light flicker."
  (let ((d (- target current)))
    (cond ((> d delta) (+ current delta))
          ((< d (- delta)) (- current delta))
          (t target))))

(defun wrap-angle (a)
  "Keep an angle in [-pi, pi). A yaw accumulated over a long session grows
without bound, and a float that has grown large has lost the precision the mouse
is trying to add to it."
  (let ((x (mod (+ a +pi+) +tau+)))
    (- (if (minusp x) (+ x +tau+) x) +pi+)))

(defun smoothstep (edge0 edge1 x)
  (let ((amount (clamp (/ (- x edge0) (- edge1 edge0)) 0.0 1.0)))
    (* amount amount (- 3.0 (* 2.0 amount)))))
