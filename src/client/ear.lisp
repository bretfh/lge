(defpackage #:lisp-graphics/client/ear
  (:use #:cl #:jscl/ffi)
  (:import-from #:lisp-graphics/client/js #:say #:aget #:alen)
  (:import-from #:lisp-graphics/wire/frame #:absent-p)
  (:import-from #:lisp-graphics/wire/view #:view-eye #:view-camera)
  (:import-from #:lisp-graphics/client/audio #:audio-context #:place #:said)
  (:documentation "The listener: where the ears are and which way they face,
and who is told when they move.")
  (:export #:ear #:on-ear #:accept-eye #:face-camera))
(in-package #:lisp-graphics/client/ear)

(defvar *ear* '(0.0 0.0 0.0)
  "Where the listener is. Held as a number as well as written into the listener,
because air absorption needs both ends of the line and a panner has no field
for it.")

(defvar *on-ear* '()
  "Name to a function called when the listener has actually moved.")

(defun on-ear (name fn)
  (setf *on-ear* (cons (cons name fn) (remove name *on-ear* :key #'car)))
  name)

(defun %face (listener fx fy fz ux uy uz)
  "Point the listener along F with U as up.

setOrientation is the older call and the six AudioParams are the newer one, the
same split PLACE handles for position. Both are taken, because Firefox has the
params and Safari had only the call for a long time."
  (if (absent-p (oget listener "forwardX"))
      ((oget listener "setOrientation") fx fy fz ux uy uz)
      (setf (oget (oget listener "forwardX") "value") fx
            (oget (oget listener "forwardY") "value") fy
            (oget (oget listener "forwardZ") "value") fz
            (oget (oget listener "upX") "value") ux
            (oget (oget listener "upY") "value") uy
            (oget (oget listener "upZ") "value") uz)))

(defun %orient (listener camera)
  "Turn the listener to face where the camera faces.

THE EARS HAD NO ORIENTATION AT ALL AND THAT IS MOST OF WHY THIS SOUNDED WRONG.
ACCEPT-EYE moved the listener's POSITION and never its facing, so the default
stood for the whole session -- forward down -Z, up +Y, fixed. With an HRTF
panner that is not a subtle error: a noise on your left stays on your left when
you turn round to look at it, which is the one thing a player tests positional
audio with and the one thing it got wrong.

THE CAMERA MATRIX IS ALREADY ON THIS FRAME, so this costs no wire and no second
message. It is the VIEW matrix -- world into eye space -- so its rows are the
camera's axes in world space, and column-major with M[c][r] flattened the way
LISP-GRAPHICS/SHARED/MATH writes it means row r is elements r, r+4, r+8. Forward is the
negative third row, because a camera looks down its own -Z; up is the second row.

TRANSLATION IS NOT READ. The fourth column is where the eye is and ACCEPT-EYE
has already had it from the frame's own EYE field, which is the same number
arrived at without inverting anything."
  (when (and (not (absent-p camera)) (>= (alen camera) 11))
    (%face listener
           (- (aget camera 2)) (- (aget camera 6)) (- (aget camera 10))
           (aget camera 1) (aget camera 5) (aget camera 9))))

(defun ear () *ear*)

(defparameter +ear-step+ 0.25
  "How far the listener moves before anything watching is told, in metres. This
runs on every view frame and what it drives is a corner frequency that halves
over fourteen metres.")

(defun %ear-moved-p (x y z)
  (let ((dx (- x (first *ear*)))
        (dy (- y (second *ear*)))
        (dz (- z (third *ear*))))
    (> (+ (* dx dx) (* dy dy) (* dz dz)) (* +ear-step+ +ear-step+))))

(defun accept-eye (parsed)
  "Move the listener to where the view frame says the eye is, and turn it to
face where the camera faces. Nothing happens before there is a context: making
one here is making it far from any gesture. Whatever watches the ear is told
when it has moved: a building's hums stand still and the player walks."
  (unless (null (audio-context))
    (let ((listener (oget (audio-context) "listener"))
          (eye (view-eye parsed)))
      (unless (absent-p eye)
        (when (>= (alen eye) 3)
          (let ((x (aget eye 0)) (y (aget eye 1)) (z (aget eye 2)))
            (place listener x y z)
            (when (%ear-moved-p x y z)
              (setf *ear* (list x y z))
              (dolist (hook (copy-list *on-ear*))
                (handler-case (funcall (cdr hook))
                  (error (e) (say (concatenate 'string "audio: the ear moved: "
                                               (said e))))))))))
      (%orient listener (view-camera parsed))))
  nil)

(defun face-camera (camera)
  "Turn the listener to face where CAMERA faces, for a camera the page composed
itself rather than one a view frame carried."
  (unless (null (audio-context))
    (%orient (oget (audio-context) "listener") camera)))
