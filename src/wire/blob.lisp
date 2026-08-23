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
  (:export #:base64 #:f32-blob #:u16-blob #:u32-blob #:single-bits))
(in-package #:lge2/wire/blob)

(defparameter +b64-chars+
  "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/")

(defun base64 (bytes)
  (let ((out (make-string-output-stream))
        (n (length bytes)))
    (loop :for i :from 0 :below n :by 3
          :do (let* ((b0 (aref bytes i))
                     (b1 (if (< (+ i 1) n) (aref bytes (+ i 1)) 0))
                     (b2 (if (< (+ i 2) n) (aref bytes (+ i 2)) 0))
                     (v (logior (ash b0 16) (ash b1 8) b2)))
                (write-char (char +b64-chars+ (ldb (byte 6 18) v)) out)
                (write-char (char +b64-chars+ (ldb (byte 6 12) v)) out)
                (write-char (if (< (+ i 1) n)
                                (char +b64-chars+ (ldb (byte 6 6) v))
                                #\=)
                            out)
                (write-char (if (< (+ i 2) n)
                                (char +b64-chars+ (ldb (byte 6 0) v))
                                #\=)
                            out)))
    (get-output-stream-string out)))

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

(defun %le-bytes (values width writer)
  (let ((out (make-array (* width (length values))
                         :element-type '(unsigned-byte 8))))
    (loop :for v :across values
          :for i :from 0
          :do (let ((bits (funcall writer v)))
                (dotimes (k width)
                  (setf (aref out (+ (* i width) k))
                        (ldb (byte 8 (* k 8)) bits)))))
    out))

(defun f32-blob (values)
  (base64 (%le-bytes (coerce values 'vector) 4 #'single-bits)))

(defun u16-blob (values)
  (base64 (%le-bytes (coerce values 'vector) 2
                     (lambda (v) (logand (round v) #xffff)))))

(defun u32-blob (values)
  (base64 (%le-bytes (coerce values 'vector) 4
                     (lambda (v) (logand (round v) #xffffffff)))))
