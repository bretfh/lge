(defpackage #:lisp-graphics/wire/blob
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
  (:export #:base64 #:f32-blob #:u8-blob #:u16-blob #:u32-blob #:single-bits
           #:f32-into #:u16-into #:u32-into
           #:raw #:raw-p #:raw-octets #:raw-u8 #:raw-u16 #:raw-f32 #:raw-base64 #:*placing*))
(in-package #:lisp-graphics/wire/blob)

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
      ((lisp-graphics/implementation:float-nan-p x) #x7fc00000)
      ((lisp-graphics/implementation:float-infinity-p x) (if (plusp x) #x7f800000 #xff800000))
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

(defparameter +buffers+ 8
  "How many scratch buffers the pool holds. A slot per thread that encodes at
once, and a thread that finds none free makes its own rather than waiting, so
this number is what it costs to keep, never what it is allowed to do.")

(defparameter +least+ 4096)

(defvar *pool* (make-array +buffers+ :initial-element nil)
  "Scratch buffers nobody is using, claimed by compare-and-swap.

A slot pool rather than a buffer per thread, because a table keyed by thread
keeps a buffer alive for every REPL thread that ever encoded and then died, and
wants either a lock or a weak table to be read safely. A slot goes to NIL when
it is claimed and back to a buffer when it is let go, and both are one
instruction.")

(defvar *scratch* (make-array 0 :element-type '(unsigned-byte 8))
  "The octets on their way to base64.

THIS BUFFER BELONGS TO ONE CALL FOR THE LENGTH OF THAT CALL. %BLOB claims one
out of the pool and rebinds this to it, so the buffer live between %LE-BYTES and
%BASE64 is nobody else's: an asset encoded from a REPL thread while a tick
broadcasts cannot land in the same octets. It used to be one buffer for the
image, which meant nothing could encode off the tick, and that stopped being a
price worth paying once meshes and textures had to be encoded too.

Rebound rather than passed, so %ROOM's growth writes the binding: a claimed
buffer that turns out too small is replaced privately, and the bigger one is
what goes back to the pool.")

(defun %claim (n)
  "A buffer of at least N octets, out of the pool or fresh.

No lock on the way through. The pool is read with SVREF and taken with
COMPARE-AND-SWAP, which is a VOP, so a claim and the release that answers it
cons nothing at all. Measured at the size flock encodes: twenty five thousand
floats cost 133360 octets a call, against a base64 string of 133336 base-chars.
The whole of the difference is the string's header, and the hundred thousand
octets of buffer those floats need are not in it."
  (declare (type fixnum n) (optimize (speed 3) (safety 1)))
  (let ((want (max +least+ n)))
    (declare (type fixnum want))
    (loop :for i :of-type fixnum :below +buffers+
          :for held := (svref *pool* i)
          :do (when (and held (eq held (lisp-graphics/implementation:compare-and-swap (svref *pool* i)
                                                                held nil)))
                (return (if (>= (length (the (simple-array (unsigned-byte 8) (*))
                                             held))
                                want)
                            held
                            (make-array want :element-type '(unsigned-byte 8)))))
          :finally (return (make-array want :element-type '(unsigned-byte 8))))))

(defun %release (buffer)
  "Put BUFFER back in the first empty slot, or drop it.

Dropped rather than kept when every slot is full, which is what bounds the pool
at +BUFFERS+ buffers however many threads went through it."
  (loop :for i :of-type fixnum :below +buffers+
        :do (when (null (lisp-graphics/implementation:compare-and-swap (svref *pool* i) nil buffer))
              (return t))))

(defun %room (n)
  (when (> n (length *scratch*))
    (setf *scratch* (make-array (max +least+ n)
                                :element-type '(unsigned-byte 8))))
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
them once.

The claim is what makes this callable off the tick. UNWIND-PROTECT rather than a
plain release, because a writer that throws on one bad value would otherwise
take a buffer out of the pool for good, and eight of those is a pool that
allocates every time forever."
  (let ((*scratch* (%claim (* width (length values)))))
    (unwind-protect
         (multiple-value-bind (bytes count) (%le-bytes values width writer)
           (%base64 bytes count))
      (%release *scratch*))))

(defun f32-blob (values)
  (%blob values 4 #'single-bits))

(defstruct (raw (:constructor %raw (octets))) octets)

(defvar *placing* nil)

(defun %raw-of (values width writer)
  (let ((*scratch* (%claim (* width (length values)))))
    (unwind-protect
         (multiple-value-bind (bytes count) (%le-bytes values width writer)
           (%raw (subseq bytes 0 count)))
      (%release *scratch*))))

(defun raw-f32 (values)
  (%raw-of values 4 #'single-bits))

(defun raw-u16 (values)
  (%raw-of values 2 (lambda (x) (logand (round x) #xffff))))

(defun raw-u8 (values)
  (if (typep values '(simple-array (unsigned-byte 8) (*)))
      (%raw (copy-seq values))
      (%raw-of values 1 (lambda (x) (logand (round x) #xff)))))

(defun raw-base64 (raw)
  (let ((octets (raw-octets raw)))
    (%base64 octets (length octets))))

(defun %into (out bits width)
  (declare (type (unsigned-byte 32) bits) (type fixnum width))
  (dotimes (i width out)
    (vector-push-extend (ldb (byte 8 (* i 8)) bits) out)))

(defun f32-into (out x)
  "One single-precision float onto OUT, little-endian, four octets.

For a game packing a row by hand against a declared layout. Every example in
this tree had written this loop itself over SINGLE-BITS, which is four lines of
byte order in a file that is otherwise about the game -- and byte order written
out four times is byte order that can be written out wrong once."
  (%into out (single-bits (float x 1.0)) 4))

(defun u16-into (out x)
  "One sixteen-bit number onto OUT, little-endian, two octets."
  (%into out (logand (round x) #xffff) 2))

(defun u32-into (out x)
  "One thirty-two-bit number onto OUT, little-endian, four octets."
  (%into out (logand (round x) #xffffffff) 4))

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
