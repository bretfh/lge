(defpackage #:lge2/client/view
  (:use #:cl #:jscl/ffi)
  (:import-from #:lge2/client/js #:aget)
  (:import-from #:lge2/wire/frame #:absent-p)
  (:import-from #:lge2/wire/view #:view-projection #:view-camera #:view-eye
                #:view-drift #:view-yaw #:view-pitch #:view-seq
                #:steer-yaw-per-count #:steer-pitch-per-count
                #:steer-pitch-min #:steer-pitch-max)
  (:import-from #:lge2/shared/look #:unacked #:settle)
  (:import-from #:lge2/shared/math #:m4mul #:m4rotation-x #:m4rotation-y
                #:m4translation)
  (:documentation "Where this page is seen from, and when.

One projection, one camera, one eye and one clock, held here because three files
read them and only a view frame or COMPOSE writes them.

A VIEW WITH A POSE IS A VIEW THE PAGE FINISHES ITSELF. The server's yaw and
pitch, plus every look sent since the one the server says it saw, is the pose
this frame is drawn from; see LGE2/WIRE/VIEW for why that is a guess and not
ownership. The eye is the server's alone and is drawn one arrival behind,
between the last two it sent, so a stream of positions that lands in bunches is
walked through evenly.")
  (:export #:*projection* #:*camera* #:*eye* #:*clock*
           #:accept-view #:accept-steer #:turn #:compose #:pose-p))
(in-package #:lge2/client/view)

(defvar *projection* nil)
(defvar *camera* nil)
(defvar *eye* nil)
(defvar *clock* 0.0)

(defvar *yaw* nil)
(defvar *pitch* nil)
(defvar *seq* 0)
(defvar *pending* '())
(defvar *yaw-per* nil)
(defvar *pitch-per* nil)
(defvar *pitch-lo* -1.5)
(defvar *pitch-hi* 1.5)
(defvar *eye-now* nil)
(defvar *eye-drift* nil)
(defvar *eye-at* nil)
(defvar *eye-error* (new #j:Float32Array 3))
(defvar *eye-shown* nil)
(defvar *eye-last* (new #j:Float32Array 3))

(defparameter +coast+ 0.25
  "Seconds of dead reckoning a page will do on one arrival before it stops
moving. Past this the server has gone quiet and guessing further is worse than
standing still.")

(defparameter +settle-seconds+ 0.12
  "How long an error between the guess and the arrival takes to fold away. Short
enough that a wall you walked into stops you promptly, long enough that the
correction is a drift and not a jump.")
(defvar *shown-yaw* nil)
(defvar *shown-pitch* nil)
(defvar *eye-mix* (new #j:Float32Array 3))
(defvar *camera-mix* (new #j:Float32Array 16))

(defun %now () ((oget #j:performance "now")))

(defun pose-p () (and *yaw* t))

(defun accept-steer (parsed)
  (let ((yaw-per (steer-yaw-per-count parsed))
        (pitch-per (steer-pitch-per-count parsed))
        (lo (steer-pitch-min parsed))
        (hi (steer-pitch-max parsed)))
    (setf *yaw-per* yaw-per
          *pitch-per* pitch-per)
    (unless (null lo) (setf *pitch-lo* lo))
    (unless (null hi) (setf *pitch-hi* hi))))

(defun turn (dx dy)
  "Count one LOOK about to go, and answer the sequence number it carries."
  (setf *seq* (+ *seq* 1))
  (when (and *yaw-per* *pitch-per*)
    (setf *pending* (cons (list *seq* dx dy) *pending*)))
  *seq*)

(defun %eye-arrived (eye drift)
  "Take the server's position and the speed it is moving at, and keep whatever
this page was already showing as an error to fold away.

THE ARRIVAL IS NOT DRAWN. A page that snapped to each one drew the walk in
sixty-millisecond steps however smooth the stream was, because an arrival is
always one trip old. What is drawn is the last guess, corrected toward the
arrival over +SETTLE-SECONDS+, which is the same picture when the guess was
right and a glide rather than a jolt when it was not."
  (let ((now (%now)))
    (dotimes (i 3)
      (setf (oget *eye-error* i)
            (if (null *eye-shown*) 0.0 (- (aget *eye-shown* i) (aget eye i)))))
    (setf *eye-now* eye
          *eye-drift* drift
          *eye-at* now)))

(defun accept-view (parsed)
  (let ((projection (view-projection parsed))
        (camera (view-camera parsed))
        (eye (view-eye parsed))
        (drift (view-drift parsed))
        (yaw (view-yaw parsed))
        (pitch (view-pitch parsed))
        (seq (view-seq parsed)))
    (unless (absent-p projection) (setf *projection* projection))
    (cond ((and (not (null yaw)) (not (null pitch)))
           (setf *yaw* yaw *pitch* pitch)
           (unless (null seq) (setf *pending* (unacked *pending* seq)))
           (unless (absent-p eye)
             (%eye-arrived eye (if (absent-p drift) nil drift))))
          (t
           (setf *yaw* nil *pitch* nil
                 *eye-now* nil *eye-drift* nil *eye-at* nil *eye-shown* nil)
           (unless (absent-p camera) (setf *camera* camera))
           (unless (absent-p eye) (setf *eye* eye))))))

(defun %mixed-eye (now)
  "Where the eye is this frame: the last arrival, carried forward at the speed
it was moving, with the error from the last arrival folded away."
  (let* ((since (max 0.0 (/ (- now *eye-at*) 1000.0)))
         (coast (min since +coast+))
         (left (max 0.0 (- 1.0 (/ since +settle-seconds+)))))
    (dotimes (i 3)
      (setf (oget *eye-mix* i)
            (+ (aget *eye-now* i)
               (if (null *eye-drift*) 0.0 (* (aget *eye-drift* i) coast))
               (* (aget *eye-error* i) left))))
    (dotimes (i 3) (setf (oget *eye-last* i) (aget *eye-mix* i)))
    (setf *eye-shown* *eye-last*)
    *eye-mix*))

(defun compose ()
  "The camera for this frame, from the pose the page holds, and whether the
orientation moved since the last one. NIL when there is no pose to build from."
  (unless (or (null *yaw*) (null *eye-now*))
    (let* ((settled (settle *yaw* *pitch* *pending* *yaw-per* *pitch-per*
                            *pitch-lo* *pitch-hi*))
           (yaw (car settled))
           (pitch (cdr settled))
           (eye (%mixed-eye (%now)))
           (m (m4mul (m4rotation-x (- pitch))
                     (m4mul (m4rotation-y (- yaw))
                            (m4translation (- (aget eye 0)) (- (aget eye 1))
                                           (- (aget eye 2)))))))
      (dotimes (i 16) (setf (oget *camera-mix* i) (svref m i)))
      (setf *camera* *camera-mix*
            *eye* eye)
      (let ((moved (not (and (eql yaw *shown-yaw*) (eql pitch *shown-pitch*)))))
        (setf *shown-yaw* yaw *shown-pitch* pitch)
        moved))))
