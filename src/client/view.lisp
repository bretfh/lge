(defpackage #:lisp-graphics/client/view
  (:use #:cl #:jscl/ffi)
  (:import-from #:lisp-graphics/client/js #:aget)
  (:import-from #:lisp-graphics/wire/frame #:absent-p)
  (:import-from #:lisp-graphics/wire/view #:view-projection #:view-camera #:view-eye
                #:view-drift #:view-yaw #:view-pitch #:view-seq #:view-boom #:view-shoulder #:view-rise
                #:steer-yaw-per-count #:steer-pitch-per-count
                #:steer-pitch-min #:steer-pitch-max)
  (:import-from #:lisp-graphics/shared/look #:unacked #:settle #:orbit)
  (:documentation "Where this page is seen from, and when.

One projection, one camera, one eye and one clock, held here because three files
read them and only a view frame or COMPOSE writes them.

A VIEW WITH A POSE IS A VIEW THE PAGE FINISHES ITSELF. The server's yaw and
pitch, plus every look sent since the one the server says it saw, is the pose
this frame is drawn from; see LISP-GRAPHICS/WIRE/VIEW for why that is a guess and not
ownership. The eye is the server's alone, and what is drawn is this page's own
running position: moved on each frame by the speed the server said the eye was
going at, and pulled toward the arrivals rather than placed by them, so a stream
that lands in bunches is still walked through evenly.")
  (:export #:*projection* #:*camera* #:*eye* #:*clock*
           #:accept-view #:accept-steer #:turn #:compose #:pose-p
           #:*eye-from* #:*yaw-from* #:settled-yaw #:*yaw* #:*eye-now*))
(in-package #:lisp-graphics/client/view)

(defvar *projection* nil)
(defvar *camera* nil)
(defvar *eye* nil)
(defvar *clock* 0.0)
(defvar *eye-from* nil)
(defvar *yaw-from* nil)

(defvar *yaw* nil)
(defvar *boom* 0.0)
(defvar *shoulder* 0.0)
(defvar *rise* 0.0)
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
(defvar *eye-shown* nil)
(defvar *eye-shown-at* nil)
(defvar *eye-last* (new #j:Float32Array 3))

(defparameter +coast+ 0.25
  "Seconds of dead reckoning a page will do on one arrival before it stops
moving. Past this the server has gone quiet and guessing further is worse than
standing still.")

(defparameter +catch-up+ 0.1
  "Seconds over which the gap between what this page is showing and where the
server says the eye is folds away.

IT IS A RATE AND NOT A DEADLINE. What is drawn each frame is the last frame's
position carried forward by the speed the eye was moving, which makes the step
between two frames the frame's own interval times that speed and nothing else.
The arrivals only ever pull on it, at this rate, so the socket's delivery jitter
reaches the correction and never the step. Measured on the compound at a walk
before this: half the frames moved the eye not at all and the next moved it
twenty-seven centimetres, at a steady sixty frames a second.")
(defvar *shown-yaw* nil)
(defvar *shown-pitch* nil)
(defvar *eye-mix* (new #j:Float32Array 3))
(defvar *camera-mix* (new #j:Float32Array 16))

(defun %now () ((oget #j:performance "now")))

(defun pose-p () (and *yaw* t))

(defun settled-yaw ()
  (and *yaw* (car (settle *yaw* *pitch* *pending* *yaw-per* *pitch-per* *pitch-lo* *pitch-hi*))))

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
  "Take the server's position and the speed it is moving at.

THE ARRIVAL IS NOT DRAWN. A page that snapped to each one drew the walk in
sixty-millisecond steps however smooth the stream was, because an arrival is
always one trip old. What this becomes is something for the drawn eye to be
pulled toward, in %MIXED-EYE."
  (setf *eye-now* eye
        *eye-drift* drift
        *eye-at* (%now)))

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
           (setf *yaw* yaw *pitch* pitch
                 *boom* (or (view-boom parsed) 0.0)
                 *shoulder* (or (view-shoulder parsed) 0.0)
                 *rise* (or (view-rise parsed) 0.0))
           (unless (null seq) (setf *pending* (unacked *pending* seq)))
           (unless (absent-p eye)
             (%eye-arrived eye (if (absent-p drift) nil drift))))
          (t
           (setf *yaw* nil *pitch* nil
                 *eye-now* nil *eye-drift* nil *eye-at* nil
                 *eye-shown* nil *eye-shown-at* nil)
           (unless (absent-p camera) (setf *camera* camera))
           (unless (absent-p eye) (setf *eye* eye))))))

(defun %mixed-eye (now)
  "Where the eye is this frame: where it was last frame, moved on by the speed
it is going at, pulled toward where the server last said it was.

THE STEP IS THIS FRAME'S INTERVAL TIMES THE SPEED, and the arrival only pulls.
Carrying forward from the arrival instead -- its position plus its speed times
the time since it landed -- puts the socket's delivery jitter into the picture,
because the time since it landed is a network measurement and the time between
two drawn frames is not."
  (let* ((dt (if (null *eye-shown-at*)
                 0.0
                 (max 0.0 (min 0.1 (/ (- now *eye-shown-at*) 1000.0)))))
         (since (max 0.0 (/ (- now *eye-at*) 1000.0)))
         (coast (min since +coast+))
         (pull (if (plusp dt) (min 1.0 (/ dt +catch-up+)) 1.0)))
    (dotimes (i 3)
      (let* ((speed (if (null *eye-drift*) 0.0 (aget *eye-drift* i)))
             (want (+ (aget *eye-now* i) (* speed coast)))
             (moved (if (null *eye-shown*)
                        want
                        (+ (aget *eye-shown* i) (* speed dt)))))
        (setf (oget *eye-mix* i) (+ moved (* (- want moved) pull)))))
    (dotimes (i 3) (setf (oget *eye-last* i) (aget *eye-mix* i)))
    (setf *eye-shown* *eye-last*
          *eye-shown-at* now)
    *eye-mix*))

(defun compose ()
  "The camera for this frame, from the pose the page holds, and whether the
orientation moved since the last one. NIL when there is no pose to build from."
  (unless (or (null *yaw*) (null *eye-now*))
    (let* ((settled (settle *yaw* *pitch* *pending* *yaw-per* *pitch-per*
                            *pitch-lo* *pitch-hi*))
           (yaw (if *yaw-from* (funcall *yaw-from* (car settled)) (car settled)))
           (pitch (cdr settled))
           (mixed (%mixed-eye (%now)))
           (eye (or (and *eye-from* (funcall *eye-from* yaw mixed)) mixed))
           (m (orbit (aget eye 0) (aget eye 1) (aget eye 2) yaw pitch *boom* *shoulder* *rise*)))
      (dotimes (i 16) (setf (oget *camera-mix* i) (svref m i)))
      (setf *camera* *camera-mix*
            *eye* eye
            (oget #j:window "lge2eye") eye)
      (let ((moved (not (and (eql yaw *shown-yaw*) (eql pitch *shown-pitch*)))))
        (setf *shown-yaw* yaw *shown-pitch* pitch)
        moved))))
