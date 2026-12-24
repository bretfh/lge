(defpackage #:lisp-graphics/serve/meter
  (:use #:cl)
  (:local-nicknames (#:d #:lisp-graphics/data))
  (:documentation "How many bytes went to whom, and as what.

NOTHING IN EITHER CODEBASE ON THIS MACHINE MEASURES THIS, and it shows. Every
delivery figure in horror-lge is a docstring written from a debugging session:
src/server.lisp:108 says the compound is a hundred and four megabytes in the
present tense, while src/gen/prim.lisp:63-88 records the change that cut wall
geometry sixteenfold and invalidated it. Two numbers in one repository, both
sincere, one of them years stale, and no way to tell which without counting.

So this counts. It is a fixnum increment on a path that already takes a lock, and
what it buys is that the next argument about how to move bytes is settled by a
measurement rather than by a docstring somebody half remembers.

BY FRAME TYPE, because the total is the least useful number. A connect that is
ninety per cent one texture and a connect that is ninety per cent draw lists have
the same total and want opposite fixes.")
  (:export #:record #:*parts* #:kind-of #:since #:forget #:report #:totals #:*on* #:bytes-of
           #:frames-of #:elapsed-of #:kinds-of))
(in-package #:lisp-graphics/serve/meter)

(defvar *on* t
  "Whether to count at all. A game that has measured what it wanted turns this
off and pays nothing.")

(defvar *seen* (d:table))

(defstruct (tally (:constructor %tally (start)))
  (start 0 :type integer)
  (bytes 0 :type fixnum)
  (frames 0 :type fixnum)
  (kinds '()))

(defun kind-of (text) (%type-of text))

(defun %type-of (text)
  "The frame's type, read out of the JSON without parsing it.

Every frame this engine sends is an object whose first key is TYPE, because
NEW-FRAME writes it first and jzon preserves insertion order. Reading eight
characters beats parsing a seven hundred kilobyte texture frame to find out it
was a texture frame."
  (let* ((at (search "\"type\":\"" text))
         (from (and at (+ at 8)))
         (to (and from (position #\" text :start from))))
    (if to (subseq text from to) "unknown")))

(defvar *parts* '())

(defun %count (tally kind n)
  (let ((had (assoc kind (tally-kinds tally) :test #'string=)))
    (if had
        (progn (incf (second had) n) (incf (third had)))
        (push (list kind n 1) (tally-kinds tally)))))

(defun record (id text)
  "Count TEXT as one frame to the client called ID."
  (when *on*
    (let ((tally (or (d:at (d:all *seen*) id)
                     (let ((fresh (%tally (get-internal-real-time))))
                       (d:keep! *seen* id fresh)
                       fresh)))
          (n (length text)))
      (incf (tally-bytes tally) n)
      (incf (tally-frames tally) 1)
      (if (stringp text)
          (%count tally (%type-of text) n)
          (let ((left n))
            (loop :for (kind . bytes) :in *parts*
                  :do (%count tally kind bytes)
                      (decf left bytes))
            (%count tally "batch" (max 0 left))))))
  text)

(defun since (id)
  (d:at (d:all *seen*) id))

(defun forget (id)
  (d:drop! *seen* id))

(defun bytes-of (id)
  (let ((tally (since id))) (and tally (tally-bytes tally))))

(defun frames-of (id)
  (let ((tally (since id))) (and tally (tally-frames tally))))

(defun elapsed-of (id)
  "Seconds since this client's first frame, as a single-float."
  (let ((tally (since id)))
    (and tally
         (/ (float (- (get-internal-real-time) (tally-start tally)) 1.0)
            internal-time-units-per-second))))

(defun kinds-of (what)
  "Traffic as (type bytes frames), largest first, for a client id or a tally.

Either, because %CLOSE forgets a client the moment it reports and anything
wanting the numbers afterwards has to have kept the tally rather than the name.
Exported because the per-type breakdown is the useful half, and a caller reaching
for it through a double colon is a caller telling you an export is missing."
  (let ((tally (if (tally-p what) what (since what))))
    (and tally (sort (copy-list (tally-kinds tally)) #'> :key #'second))))

(defun totals ()
  "Every client's tally, newest last, for reading at a REPL."
  (sort (d:pairs (d:all *seen*)) #'string< :key (lambda (pair) (string (car pair)))))

(defun report (id &optional (stream *standard-output*))
  "One client's traffic, largest kind first.

Printed on leave, because the number anybody wants is what a whole session cost
and that is not known until it is over."
  (let ((tally (since id)))
    (when tally
      (format stream "~&; ~a: ~:d bytes in ~:d frames over ~,1fs~%"
              id (tally-bytes tally) (tally-frames tally) (elapsed-of id))
      (dolist (row (sort (copy-list (tally-kinds tally)) #'> :key #'second))
        (format stream ";   ~12a ~:d in ~:d~%"
                (first row) (second row) (third row)))
      tally)))
