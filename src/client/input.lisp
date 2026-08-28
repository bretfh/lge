(defpackage #:lge2/client/input
  (:use #:cl #:jscl/ffi)
  (:import-from #:lge2/client/js #:+true+ #:say)
  (:import-from #:lge2/client/net #:send)
  (:import-from #:lge2/client/audio #:unlock-audio)
  (:import-from #:lge2/wire/view #:look)
  (:import-from #:lge2/wire/scene #:act)
  (:documentation "Keys, the pointer, and the lock that makes a mouse a mouse.

Its own file because RUN.LISP was two files: the frame loop and this. They share
nothing but the socket -- the loop never reads a key and nothing here ever draws.

DELTAS ARE ACCUMULATED AND SENT ONCE A FRAME. A browser delivers several
mousemove events between two frames, and one LOOK frame per event is a socket
carrying a hundred messages a second to say what one could. UNADJUSTEDMOVEMENT
asks for the raw delta: pointer acceleration is a setting about a cursor and
there is no cursor here.

AND IT IS THE ONE PLACE AUDIO IS ALLOWED TO START. An AudioContext is made
suspended and only a user gesture may run it, so a sound started off an arriving
frame silently never plays -- which is what lge does, with nothing in it saying
so. UNLOCK-AUDIO is called on every press rather than the first, because it is a
no-op once the context is running.

EVERY HELD KEY IS RELEASED WHEN THE LOCK GOES. The browser sends no keyup for
anything that was down when focus left, so a key held at that moment stays held
forever and the player walks into a wall until they press it again.")
  (:export #:watch-input #:send-look #:release-held #:locked-p #:held
           #:pointer-dx #:pointer-dy #:buttons))
(in-package #:lge2/client/input)

(defvar *held* '())
(defvar *dx* 0.0)
(defvar *dy* 0.0)
(defvar *buttons* 0)
(defvar *locked* nil)
(defvar *canvas* nil
  "The element the pointer is locked to. Handed in rather than reached for,
because RUN.LISP owns the canvas and a file that asked it for one would make
the two of them circular.")

(defun held () *held*)
(defun pointer-dx () *dx*)
(defun pointer-dy () *dy*)
(defun buttons () *buttons*)

(defun send-look ()
  "The accumulated pointer movement, once, if there was any.

Coalesced rather than sent per event: a browser delivers several mousemove
events between two frames and one frame per event is a hundred messages a second
saying what one could."
  (when (or (/= *dx* 0.0) (/= *dy* 0.0))
    (send (look :dx *dx* :dy *dy* :buttons *buttons*))
    (setf *dx* 0.0 *dy* 0.0)))

(defun release-held ()
  (dolist (code *held*)
    (send (act :name code :down nil :x 0.0 :y 0.0)))
  (setf *held* '()))

(defun %lock-options ()
  (let ((options (new #j:Object)))
    (setf (oget options "unadjustedMovement") +true+)
    options))

(defun %ask-for-lock ()
  (handler-case ((oget *canvas* "requestPointerLock") (%lock-options))
    (error () (handler-case ((oget *canvas* "requestPointerLock"))
                (error () nil)))))

(defun locked-p ()
  (eq (oget #j:document "pointerLockElement") *canvas*))

(defun %watch-lock ()
  ((oget #j:document "addEventListener") "pointerlockchange"
   (lambda (event)
     (declare (ignore event))
     (setf *locked* (locked-p))
     (unless *locked*
       (setf *dx* 0.0 *dy* 0.0 *buttons* 0)
       (release-held))))
  ((oget *canvas* "addEventListener") "click"
   (lambda (event)
     (declare (ignore event))
     (unless (locked-p) (%ask-for-lock)))))

(defun %watch-pointer ()
  ((oget #j:window "addEventListener") "mousemove"
   (lambda (event)
     (when *locked*
       (setf *dx* (+ *dx* (oget event "movementX"))
             *dy* (+ *dy* (oget event "movementY"))))))
  ((oget #j:window "addEventListener") "mousedown"
   (lambda (event) (setf *buttons* (oget event "buttons"))))
  ((oget #j:window "addEventListener") "mouseup"
   (lambda (event) (setf *buttons* (oget event "buttons"))))
  ((oget *canvas* "addEventListener") "pointerdown"
   (lambda (event)
     (unlock-audio)
     (let ((box ((oget *canvas* "getBoundingClientRect"))))
       (send (act :name "pointer" :down t
                  :x (- (oget event "clientX") (oget box "left"))
                  :y (- (oget event "clientY") (oget box "top"))))))))

(defun %watch-keys ()
  ((oget #j:window "addEventListener") "keydown"
   (lambda (event)
     (unless (clbool (oget event "repeat"))
       (let ((code (clstring (oget event "code"))))
         (setf *held* (cons code (remove code *held* :test #'string=)))
         (send (act :name code :down t :x 0.0 :y 0.0))))))
  ((oget #j:window "addEventListener") "keyup"
   (lambda (event)
     (let ((code (clstring (oget event "code"))))
       (setf *held* (remove code *held* :test #'string=))
       (send (act :name code :down nil :x 0.0 :y 0.0))))))

(defun watch-input (canvas)
  (setf *canvas* canvas)
  (%watch-keys)
  (%watch-pointer)
  (%watch-lock))
