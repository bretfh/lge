(defpackage #:lisp-graphics/shared/rnd
  (:use #:cl)
  (:import-from #:lisp-graphics/shared/scalar #:flo)
  (:documentation "A pseudo-random generator that answers the same numbers in
both images.

THE POINT IS AGREEMENT, NOT QUALITY. The server and the client run the same
lisp, and anything either of them generates from a shared seed has to come out
the same or the two disagree about a world they are both simulating. A
generator that is merely good is no use here if it is good differently on each
side.

Park-Miller, and NOT xorshift64. Xorshift masks to 64 bits, and every JSCL
number is a double with 53 bits of mantissa, so the mask silently dropped the
top 11 bits on the client and kept them on the server: the same seed produced
DIFFERENT sequences in the two images. Park-Miller's largest intermediate is
48271 * (2^31 - 1), about 1.04e14, well under the 9.0e15 a double represents
exactly, so every step is exact on both sides and the agreement is testable
rather than hoped for.

No integer division and no bitwise operations anywhere in this file, for the
same reason: JSCL has no numeric tower, so (/ 1 2) is 1/2 on the server and 0.5
on the client. MOD is exact on integers in both and is all this needs.")
  (:export #:rng #:make-rng #:rng-state #:rnd-raw #:rnd #:rnd-int #:rnd-pick
           #:rnd-chance #:rnd-range))

(in-package #:lisp-graphics/shared/rnd)

(defstruct (rng (:constructor %make-rng (state)))
  state)

(defconstant +m+ 2147483647
  "2^31 - 1. Park-Miller's modulus, and prime, which is what makes every state
other than zero part of one long cycle rather than several short ones.")

(defconstant +a+ 48271
  "Park-Miller's multiplier. 16807 is the older choice and passes fewer tests;
48271 is the one the 1993 revision settled on and is what the published test
vector for this generator is stated against.")

(defconstant +displaced+ 316050595
  "Where a seed of zero lands. Zero and the modulus are both fixed points of the
recurrence, so a seed landing on either has to be moved somewhere.

horror-lge moved it to 2463534242, which is LARGER THAN THE MODULUS -- residue
from the xorshift generator this one replaced, where that number is a
conventional default seed. Park-Miller has no state above +M+, so that value
left the generator outside its own range until the first draw's MOD pulled it
back in. The number here is that same seed reduced into the modulus, so the
range invariant holds from construction and a test can assert it without an
exception for the first call.")

(defun make-rng (seed)
  "A generator seeded with anything: a negative number, a huge number, zero."
  (let ((s (mod (abs seed) +m+)))
    (%make-rng (if (zerop s) +displaced+ s))))

(defun rnd-raw (r)
  "The next state of R, an integer in [1, +M+ - 1], and the value every other
function here is built from."
  (setf (rng-state r) (mod (* +a+ (rng-state r)) +m+)))

(defun rnd (r)
  "A float in [0,1). Divided by a float and never by an integer, so the answer
is a float in both images rather than a ratio on the server."
  (/ (flo (rnd-raw r)) (flo +m+)))

(defun rnd-int (r n)
  "An integer in [0,N). Modulo, so the low values are very slightly likelier
when N does not divide +M+; at the sizes anything in a game asks for, that bias
is far below what the caller could measure."
  (if (<= n 1) 0 (mod (rnd-raw r) n)))

(defun rnd-pick (r seq)
  "An element of SEQ, or NIL when SEQ is empty."
  (let ((v (coerce seq 'vector)))
    (when (plusp (length v))
      (aref v (rnd-int r (length v))))))

(defun rnd-chance (r p)
  "True with probability P."
  (< (rnd r) p))

(defun rnd-range (r lo hi)
  "An integer in [LO, HI], both ends included."
  (+ lo (rnd-int r (max 1 (1+ (- hi lo))))))
