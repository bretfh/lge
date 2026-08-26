(defpackage #:lge2/wire/blob
  (:use #:cl)
  (:documentation "Numbers in bulk, as base64, on the way out. Nothing decodes
here: the client hands the string to atob and takes a typed array as a view onto
the resulting buffer, so no per-element work happens on either side.

A string rather than a JSON array for two reasons, and the second is the one
that bites. jzon would write thirty thousand floats as decimal text for the
browser to parse one at a time, which is merely slow. The fatal one is that
geometry compiled into a client rather than sent to one is a literal form, and
JSCL's reader overflows its stack on a large one at around five thousand
elements. A string is a string at any length.")
  (:export #:base64 #:f32-blob #:u8-blob #:u16-blob #:u32-blob #:single-bits))
(in-package #:lge2/wire/blob)

(defparameter +b64-chars+
  "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/")

(declaim (inline %triple))

(defun %triple (out at b0 b1 b2 have)
  "One group of three octets as four characters, at AT. HAVE is how many of the
three were real, so the padding goes in the right places."
  (declare (type simple-base-string out)
           (type fixnum at have)
           (type (unsigned-byte 8) b0 b1 b2)
           (optimize (speed 3) (safety 1)))
  (let ((v (logior (ash b0 16) (ash b1 8) b2)))
    (declare (type (unsigned-byte 24) v))
    (setf (schar out at) (schar +b64-chars+ (ldb (byte 6 18) v))
          (schar out (+ at 1)) (schar +b64-chars+ (ldb (byte 6 12) v))
          (schar out (+ at 2)) (if (> have 1)
                                   (schar +b64-chars+ (ldb (byte 6 6) v))
                                   #\=)
          (schar out (+ at 3)) (if (> have 2)
                                   (schar +b64-chars+ (ldb (byte 6 0) v))
                                   #\=)))
  (+ at 4))

(defun %base64 (bytes count)
  "BYTES as base64, in one allocation.

The obvious version writes a character at a time into a string output stream
over an intermediate byte array over a copy of the input, and at twenty five
thousand boids that was eight milliseconds and seventeen megabytes a frame,
against a tick that allocates nothing at all. The output length is known before
anything is written, so it is written once, in place."
  (declare (type (simple-array (unsigned-byte 8) (*)) bytes)
           (type fixnum count)
           (optimize (speed 3) (safety 1)))
  (let* ((n count)
         (out (make-string (* 4 (ceiling n 3)) :element-type 'base-char))
         (at 0))
    (declare (type fixnum n at) (type simple-base-string out))
    (loop :for i :of-type fixnum :from 0 :below n :by 3
          :do (let ((left (- n i)))
                (declare (type fixnum left))
                (setf at (%triple out at
                                  (aref bytes i)
                                  (if (> left 1) (aref bytes (+ i 1)) 0)
                                  (if (> left 2) (aref bytes (+ i 2)) 0)
                                  (min left 3)))))
    out))

(defun base64 (bytes &optional count)
  "BYTES as base64. Anything holding octets will do; the fast path wants them
already in a specialised array and everything the engine sends is."
  (let ((octets (if (typep bytes '(simple-array (unsigned-byte 8) (*)))
                    bytes
                    (coerce bytes '(simple-array (unsigned-byte 8) (*))))))
    (%base64 octets (or count (length octets)))))

(defun single-bits (x)
  "The IEEE-754 binary32 encoding of X, as an (unsigned-byte 32).

Written out rather than taken from SB-KERNEL, because an engine that can only
encode a float on one implementation is not an engine. Zero, infinity and NaN
are named rather than derived: DECODE-FLOAT on any of them either signals or
answers something that cannot be scaled back."
  (let ((x (float x 1.0)))
    (cond
      ((zerop x) (if (minusp (float-sign x)) #x80000000 0))
      ((sb-ext:float-nan-p x) #x7fc00000)
      ((sb-ext:float-infinity-p x) (if (plusp x) #x7f800000 #xff800000))
      (t
       (let ((sign (if (minusp x) 1 0))
             (a (abs x)))
         (multiple-value-bind (significand exponent) (decode-float a)
           (let ((e (+ exponent 126)))
             (cond
               ((> e 254) (logior (ash sign 31) #x7f800000))
               ((< e 1)
                (logior (ash sign 31)
                        (min (round (* (float a 1d0) (expt 2d0 149))) #x7fffff)))
               (t
                (let ((mantissa (round (* (- (* significand 2) 1) (expt 2 23)))))
                  (when (= mantissa (expt 2 23))
                    (setf mantissa 0
                          e (1+ e)))
                  (logior (ash sign 31) (ash e 23) mantissa)))))))))))

(defvar *scratch* (make-array 0 :element-type '(unsigned-byte 8))
  "The octets on their way to base64, kept between frames.

One buffer rather than an allocation a frame. It is live only between %LE-BYTES
and BASE64 inside one call, so two threads encoding at once would tread on each
other, which is why nothing encodes off the tick.")

(defun %room (n)
  (when (> n (length *scratch*))
    (setf *scratch* (make-array (max 4096 n) :element-type '(unsigned-byte 8))))
  *scratch*)

(defun %le-bytes (values width writer)
  "VALUES as little-endian octets in the scratch buffer, and how many are real.

The buffer is usually longer than the answer, so the count comes back rather
than the length being trusted."
  (let* ((count (length values))
         (bytes (* width count))
         (out (%room bytes)))
    (declare (type (simple-array (unsigned-byte 8) (*)) out)
             (type vector values)
             (type fixnum count width bytes)
             (optimize (speed 3) (safety 1)))
    (dotimes (i count)
      (let ((bits (funcall writer (aref values i)))
            (at (* i width)))
        (declare (type (unsigned-byte 32) bits) (type fixnum at))
        (dotimes (k width)
          (setf (aref out (+ at k)) (ldb (byte 8 (* k 8)) bits)))))
    (values out bytes)))

(defun %blob (values width writer)
  "VALUES as base64, without copying them first.

COERCE to VECTOR here looks free and is not: on a specialised array it makes a
general one, which is every element boxed. At twenty five thousand boids that
was a hundred and seventy five thousand fresh floats a frame, to read each of
them once."
  (multiple-value-bind (bytes count) (%le-bytes values width writer)
    (%base64 bytes count)))

(defun f32-blob (values)
  (%blob values 4 #'single-bits))

(defun u8-blob (values)
  "VALUES as base64.

An octet vector is already the bytes, so it goes out without touching the
scratch buffer at all. That is the case that matters: a texture is hundreds of
kilobytes of octets that are octets, and copying them through a rounding
lambda to arrive at what they already were is the whole cost of sending one."
  (if (typep values '(simple-array (unsigned-byte 8) (*)))
      (%base64 values (length values))
      (%blob values 1 (lambda (v) (logand (round v) #xff)))))

(defun u16-blob (values)
  (%blob values 2 (lambda (v) (logand (round v) #xffff))))

(defun u32-blob (values)
  (%blob values 4 (lambda (v) (logand (round v) #xffffffff))))
