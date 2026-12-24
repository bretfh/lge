(defpackage #:lisp-graphics/serve/digest
  (:use #:cl)
  (:documentation "Octets to sixteen hex digits, for a URL that names content
rather than a file. Used by the asset store and by the page for its bundle.")
  (:export #:hash-of))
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
