(defpackage #:lisp-graphics/client/mouse
  (:use #:cl #:jscl/ffi)
  (:import-from #:lisp-graphics/client/js #:+false+)
  (:import-from #:lisp-graphics/client/net #:send)
  (:import-from #:lisp-graphics/client/input #:locked-p #:buttons #:cursor-at)
  (:import-from #:lisp-graphics/client/lock #:ask-for-lock)
  (:import-from #:lisp-graphics/client/keys #:*held* #:hold)
  (:import-from #:lisp-graphics/client/render #:*on-frame*)
  (:import-from #:lisp-graphics/wire/scene #:act)
  (:import-from #:lisp-graphics/wire/mouse #:mouse-free #:mouse-cursor #:mouse-loose))
(in-package #:lisp-graphics/client/mouse)

(defvar *on* nil)
(defvar *loose* nil)
(defvar *pointer* nil)
(defvar *shown* nil)
(defvar *capturing* nil)
(defvar *pressed* '())

(defun %style (canvas)
  (let ((style (oget canvas "style")))
    (setf (oget style "position") (jsstring "fixed")
          (oget style "left") (jsstring "0px")
          (oget style "top") (jsstring "0px")
          (oget style "pointerEvents") (jsstring "none")
          (oget style "zIndex") (jsstring "1000")
          (oget style "display") (jsstring "none"))
    ((oget (oget #j:document "body") "appendChild") canvas)
    (when *pointer* ((oget *pointer* "remove")))
    (setf *pointer* canvas *shown* nil)))

(defun %canvas (w h)
  (let ((canvas ((oget #j:document "createElement") (jsstring "canvas"))))
    (setf (oget canvas "width") w (oget canvas "height") h)
    canvas))

(defun %arrow ()
  (let* ((canvas (%canvas 14 20))
         (pen ((oget canvas "getContext") (jsstring "2d"))))
    ((oget pen "beginPath"))
    ((oget pen "moveTo") 1 1)
    ((oget pen "lineTo") 1 16)
    ((oget pen "lineTo") 5 12)
    ((oget pen "lineTo") 8 18)
    ((oget pen "lineTo") 10 17)
    ((oget pen "lineTo") 7 11)
    ((oget pen "lineTo") 12 11)
    ((oget pen "closePath"))
    (setf (oget pen "fillStyle") (jsstring "#fff")
          (oget pen "strokeStyle") (jsstring "#000"))
    ((oget pen "fill"))
    ((oget pen "stroke"))
    (%style canvas)))

(defun %picture (bytes)
  (let* ((head (new #j:Uint8Array bytes 0 4))
         (w (+ (oget head 0) (* 256 (oget head 1))))
         (h (+ (oget head 2) (* 256 (oget head 3))))
         (canvas (%canvas w h))
         (image (new #j:ImageData (new #j:Uint8ClampedArray bytes 4 (* 4 w h)) w h)))
    ((oget ((oget canvas "getContext") (jsstring "2d")) "putImageData") image 0 0)
    (%style canvas)))

(defun %accept (parsed)
  (let ((cursor (mouse-cursor parsed)))
    (setf *on* (and (mouse-free parsed) t)
          *loose* (and (mouse-loose parsed) t)
          lisp-graphics/client/input:*free-cursor* *on*
          lisp-graphics/client/lock:*inhibit-lock* *loose*)
    (when (and *loose* (locked-p)) (#j:document:exitPointerLock))
    (when *on*
      (if (and (stringp cursor) (plusp (length cursor)))
          ((oget ((oget (#j:fetch (jsstring cursor)) "then")
                  (lambda (response) ((oget response "arrayBuffer"))))
                 "then")
           #'%picture)
          (%arrow)))))

(lisp-graphics/client/net:on "mouse" #'%accept)

(defun %hide (held)
  "Leave the cursor loose between right-button steering gestures."
  (when (and *on* *loose*)
    (let ((canvas lisp-graphics/client/lock:*target*))
      (when canvas (setf (oget (oget canvas "style") "cursor") (jsstring "none"))))
    (cond ((and (logbitp 1 held) (lisp-graphics/client/input:may-lock-p))
           (unless *capturing*
             (setf *capturing* t)
             (let ((lisp-graphics/client/lock:*inhibit-lock* nil)) (ask-for-lock))))
          (t (setf *capturing* nil)
             (when (locked-p) (#j:document:exitPointerLock))))))

(defun %buttons (event)
  (send (act :name "buttons" :action "" :down t :x (logand (oget event "buttons") 3) :y 0.0 :seq 0)))

((oget #j:window "addEventListener") "contextmenu"
 (lambda (event) (when *on* ((oget event "preventDefault")))))

((oget #j:window "addEventListener") "mousedown"
 (lambda (event)
   (when *on*
     (unless (or *loose* (locked-p)) (ask-for-lock))
     (%hide (logand (oget event "buttons") 3))
     (%buttons event))))

((oget #j:window "addEventListener") "mouseup"
 (lambda (event) (when *on* (%hide (logand (oget event "buttons") 3)) (%buttons event))))

(defun %place (seconds)
  "Handle a pending lock that resolves after release or a UI takeover."
  (declare (ignore seconds))
  (when (and *on* *loose*)
    (let ((canvas lisp-graphics/client/lock:*target*))
      (when canvas
        (setf (oget (oget canvas "style") "cursor") (jsstring "none"))))
    (unless (and *capturing* (logbitp 1 (buttons)) (lisp-graphics/client/input:may-lock-p))
      (setf *capturing* nil)
      (when (locked-p) (#j:document:exitPointerLock))))
  (when *pointer*
    (let ((at (cursor-at))
          (show (and *on* (#j:document:hasFocus)
                     (if *loose*
                         (not (and *capturing* (logbitp 1 (buttons))))
                         (and (locked-p) (zerop (logand (buttons) 3)))))))
      (when (and show at)
        (setf (oget (oget *pointer* "style") "transform")
              (jsstring (concatenate 'string "translate(" (princ-to-string (car at)) "px,"
                                     (princ-to-string (cdr at)) "px)"))))
      (unless (eq show *shown*)
        (setf *shown* show
              (oget (oget *pointer* "style") "display")
              (if (and show at) (jsstring "block") (jsstring "none")))))))

(push #'%place *on-frame*)

((oget #j:window "addEventListener") "keydown"
 (lambda (event)
   (let ((code (clstring (oget event "code"))))
     (unless (member code *pressed* :test #'string=) (push code *pressed*)))))

((oget #j:window "addEventListener") "keyup"
 (lambda (event)
   (setf *pressed* (remove (clstring (oget event "code")) *pressed* :test #'string=))))

((oget #j:window "addEventListener") "blur"
 (lambda (event) (declare (ignore event)) (setf *pressed* '())))

(defun %press-again ()
  "Do not replay the key that opened a UI on deliberate unlock. A delayed
GRAB may arrive while the player still holds Enter or the menu key."
  (when (lisp-graphics/client/input:may-lock-p)
    (dolist (code *pressed*)
      (unless (or (string= code "Escape") (member code *held* :test #'string=))
        (setf *held* (cons code *held*))
        (send (act :name code :action (hold code) :down t :x 0.0 :y 0.0 :seq 0))))))

((oget #j:document "addEventListener") "pointerlockchange"
 (lambda (event)
   (declare (ignore event))
   (when (and *on* (not (locked-p)))
     ((oget #j:window "setTimeout") #'%press-again 0))))

((oget #j:window "addEventListener") "mousemove"
 (lambda (event)
   (when (and *on* (not (locked-p)) (/= 0 (logand (oget event "buttons") 3)))
     (setf lisp-graphics/client/input::*dx* (+ lisp-graphics/client/input::*dx* (oget event "movementX"))
           lisp-graphics/client/input::*dy* (+ lisp-graphics/client/input::*dy* (oget event "movementY"))))))

(let ((options (new #j:Object)))
  (setf (oget options "passive") +false+)
  ((oget #j:window "addEventListener") "wheel"
   (lambda (event)
     (cond (*on*
            ((oget event "preventDefault"))
            (send (act :name "wheel" :action "" :down t :x 0.0 :y (oget event "deltaY") :seq 0)))
           ((and (not (lisp-graphics/client/input:may-lock-p)) (/= 0 (oget event "deltaY")))
            ((oget event "preventDefault"))
            (multiple-value-bind (x y) (lisp-graphics/client/input::%press-at event)
              (send (act :name "scroll" :x x :y y :seq (if (> (oget event "deltaY") 0) -1 1)))))))
   options))
