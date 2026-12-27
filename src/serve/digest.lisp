(defpackage #:lisp-graphics/serve/digest
  (:use #:cl)
  (:documentation "Octets to sixteen hex digits, for a URL that names content
rather than a file. Used by the asset store and by the page for its bundle.")
  (:export #:hash-of #:sha-256))
(in-package #:lisp-graphics/serve/digest)

(defun hash-of (octets)
  "OCTETS as sixteen hex digits, for putting in a URL.

TWO THIRTY-TWO BIT LANES IN ONE PASS AND NOT ONE SIXTY-FOUR BIT HASH. A fixnum
on this implementation is sixty-two bits, so a 64-bit FNV multiplies into a
bignum on every one of seven hundred thousand octets and allocates all the way
down a tileset. FNV-1a and djb2 side by side stay inside a fixnum -- the widest
intermediate is a 32-bit accumulator times 16777619, which is under 2^56 -- and
answer sixty-four bits between them for one walk of the bytes.

Not a cryptographic hash and it does not have to be. What it stands against is
two assets in one image colliding by accident, and it is not asked to stand
against anyone choosing octets on purpose: nothing here serves what it was not
handed by the image itself."
  (declare (type (simple-array (unsigned-byte 8) (*)) octets)
           (optimize (speed 3) (safety 1)))
  (let ((a 2166136261)
        (b 5381))
    (declare (type (unsigned-byte 32) a b))
    (dotimes (i (length octets))
      (let ((x (aref octets i)))
        (setf a (ldb (byte 32 0) (* (logxor a x) 16777619))
              b (ldb (byte 32 0) (+ (* b 33) x)))))
    (format nil "~(~8,'0x~8,'0x~)" a b)))

(deftype word () '(unsigned-byte 32))
(defun fraction (root)
  "The first 32 bits after the point of the ROOT-th root of the primes, as SHA-256 defines its constants."
  (lambda (prime)
    (let* ((scaled (* prime (ash 1 (* 32 root)))) (low 0) (high (ash 1 40)))
      (loop while (< (1+ low) high) do (let ((middle (ash (+ low high) -1))) (if (<= (expt middle root) scaled) (setf low middle) (setf high middle))))
      (ldb (byte 32 0) low))))
(defun primes (count)
  (loop with found = nil for n from 2 until (= count (length found))
        do (when (notany (lambda (prime) (zerop (mod n prime))) found) (setf found (append found (list n))))
        finally (return found)))
(defun words (list) (coerce list '(simple-array word (*))))
(declaim (type (simple-array word (*)) *steps* *start*))
(defparameter *steps* (words (mapcar (fraction 3) (primes 64))))
(defparameter *start* (words (mapcar (fraction 2) (primes 8))))

(defun digest-block (octets at state plan)
  (declare (type (simple-array (unsigned-byte 8) (*)) octets) (type fixnum at) (type (simple-array word (*)) state plan) (optimize (speed 3) (safety 0)))
  (macrolet ((sum (&rest terms) (reduce (lambda (a b) `(ldb (byte 32 0) (+ (the word ,a) (the word ,b)))) terms))
             (turn (x n) `(logior (ash (the word ,x) ,(- n)) (ldb (byte 32 0) (ash (ldb (byte ,n 0) (the word ,x)) ,(- 32 n)))))
             (mixed (x a b c) `(logxor (turn ,x ,a) (turn ,x ,b) ,c)))
    (dotimes (i 16)
      (let ((k (+ at (* 4 i))))
        (declare (type fixnum k))
        (setf (aref plan i) (logior (ash (aref octets k) 24) (ash (aref octets (+ k 1)) 16) (ash (aref octets (+ k 2)) 8) (aref octets (+ k 3))))))
    (loop for i of-type fixnum from 16 below 64
          do (let ((x (aref plan (- i 15))) (y (aref plan (- i 2))))
               (setf (aref plan i) (sum (aref plan (- i 16)) (mixed x 7 18 (ash x -3)) (aref plan (- i 7)) (mixed y 17 19 (ash y -10))))))
    (let ((a (aref state 0)) (b (aref state 1)) (c (aref state 2)) (d (aref state 3)) (e (aref state 4)) (f (aref state 5)) (g (aref state 6)) (h (aref state 7)))
      (declare (type word a b c d e f g h))
      (dotimes (i 64)
        (let ((one (sum h (mixed e 6 11 (turn e 25)) (logxor (logand e f) (logand (logxor e #xffffffff) g)) (aref *steps* i) (aref plan i)))
              (two (sum (mixed a 2 13 (turn a 22)) (logxor (logand a b) (logand a c) (logand b c)))))
          (setf h g g f f e e (sum d one) d c c b b a a (sum one two))))
      (loop for value of-type word in (list a b c d e f g h) for i of-type fixnum from 0
            do (setf (aref state i) (sum (aref state i) value))))))

(defun sha-256 (octets)
  "The SHA-256 of OCTETS as lower-case hex digits."
  (let* ((octets (coerce octets '(simple-array (unsigned-byte 8) (*)))) (size (length octets)) (whole (* 64 (floor size 64)))
         (state (copy-seq *start*)) (plan (make-array 64 :element-type 'word))
         (rest (make-array (if (< (- size whole) 56) 64 128) :element-type '(unsigned-byte 8) :initial-element 0)))
    (loop for at from 0 below whole by 64 do (digest-block octets at state plan))
    (replace rest octets :start2 whole)
    (setf (aref rest (- size whole)) 128)
    (dotimes (i 8) (setf (aref rest (- (length rest) 1 i)) (ldb (byte 8 (* 8 i)) (* 8 size))))
    (loop for at from 0 below (length rest) by 64 do (digest-block rest at state plan))
    (format nil "~(~{~8,'0X~}~)" (coerce state 'list))))
