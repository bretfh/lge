(defpackage #:lisp-graphics/client/input
  (:use #:cl #:jscl/ffi)
  (:import-from #:lisp-graphics/client/js #:say)
  (:import-from #:lisp-graphics/client/keys #:*held* #:*down* #:held #:keymap-of #:action-of
                #:held-p #:hold #:let-go #:accept-keymap
                #:virtual-action #:send-key #:release-virtual)
  (:import-from #:lisp-graphics/client/lock #:*target* #:ask-for-lock #:locked-p)
  (:import-from #:lisp-graphics/client/net #:send #:on)
  (:import-from #:lisp-graphics/client/audio #:unlock-audio)
  (:import-from #:lisp-graphics/wire/view #:look #:grab-lock)
  (:import-from #:lisp-graphics/client/view #:turn)
  (:import-from #:lisp-graphics/wire/scene #:act)
  (:documentation "Translate keyboard and pointer events into actions for the game server.

Each ACT includes the physical code even if the keymap has no binding.
The keys module tracks counts per action so HELD-P is a lookup.
A press also unlocks audio when the browser requires a user gesture.

REPORT-IN supplies the game's declared dimensions. Scale pointer
coordinates from the element rectangle into that space for hit testing.
GRAB controls whether a click can lock the pointer. Under capture,
request raw movement and accumulate deltas until the next frame.

Release held keys on focus loss or unexpected unlock. LOCK-FOR-DRAG
and FINISH-DRAG allow deliberate short captures without interrupting
movement between gestures.")
  (:export #:watch-input #:send-look #:send-hover #:release-held #:locked-p #:held
           #:pointer-dx #:pointer-dy #:buttons #:accept-grab #:may-lock-p
           #:lock-for-drag #:finish-drag
           #:report-in
           #:accept-keymap #:action-of #:held-p #:keymap-of
           #:virtual-action #:send-key #:release-virtual #:nudge-look
           #:touch-mode-p #:set-touch-mode #:*on-grab* #:*free-cursor* #:cursor-at))
(in-package #:lisp-graphics/client/input)

(defvar *dx* 0.0)
(defvar *dy* 0.0)
(defvar *buttons* 0)
(defvar *locked* nil)
(defvar *may-lock* t
  "Whether a click on the canvas may ask for pointer lock. True until a GRAB
frame says otherwise, so a game that never sends one behaves as it always did.")
(defvar *canvas* nil
  "The element the pointer is locked to. Handed in rather than reached for,
because RUN.LISP owns the canvas and a file that asked it for one would make
the two of them circular.")

(defvar *warped* nil
  "Whether the next MOUSEMOVE is the browser's warp and not the player's hand.

TAKING THE LOCK MOVES THE CURSOR, AND THE MOVE IS REPORTED. The browser puts the
pointer in the middle of the element it has just locked, and the first MOUSEMOVE
after that carries a MOVEMENTX measured from wherever the cursor WAS -- so the
count is the distance from the centre to whatever the player last clicked. A
menu whose RESUME button sits in a corner therefore hands the game half a screen
of yaw the instant the mouse comes back, and the view swings by exactly the
width of the gesture that resumed it.

THE UNLOCK EDGE WAS ALWAYS RESET AND THE LOCK EDGE NEVER WAS. See %WATCH-LOCK,
which zeroes the accumulator when the lock goes; this is that reset's missing
other half, and the asymmetry is the whole of the bug.")

(defparameter +bolt+ 400
  "Counts in one event past which it was not a hand.

BELT AND BRACES BEHIND *WARPED*, and cheap. A mouse reports every few
milliseconds and no flick a wrist can make covers four hundred counts between
two of them; a warp, a driver hiccup and a synthetic event all can. The event is
DROPPED and not clamped, because a number this size is not a movement that
arrived slightly wrong -- it is not a movement.")

(defvar *reported* nil
  "The size a press is reported in, as (width . height), or NIL for the
framebuffer's own.")

(defvar *at* nil
  "Where the loose pointer last was on the page, as (client-x . client-y), or
NIL before it has moved.")

(defvar *moved* nil
  "Whether *AT* has changed since SEND-HOVER last reported it.")

(defvar *touch-mode* nil)
(defvar *on-grab* nil)
(defvar *free-cursor* nil)

(defun cursor-at () *at*)

(defvar *drag-lock* nil)
(defvar *finishing-drag* nil)

(defun lock-for-drag ()
  (when (and *may-lock* (not (locked-p)))
    (setf *drag-lock* t)
    (let ((lisp-graphics/client/lock:*inhibit-lock* nil)) (ask-for-lock))))

(defun finish-drag ()
  (when (locked-p)
    (setf *finishing-drag* t)
    (#j:document:exitPointerLock)))

(defun %warp-p (mx my)
  "Reject a drag delta only when it matches a warp to the viewport centre.
The browser may deliver real movement first."
  (setf *warped* nil)
  (or (not *drag-lock*) (null *at*)
      (and (<= (abs (- (+ (car *at*) mx) (* .5 (oget #j:window "innerWidth")))) 1.)
           (<= (abs (- (+ (cdr *at*) my) (* .5 (oget #j:window "innerHeight")))) 1.))))

(defun %nudge-cursor (dx dy)
  (let* ((box ((oget *canvas* "getBoundingClientRect")))
         (left (oget box "left")) (top (oget box "top"))
         (right (+ left (oget box "width"))) (bottom (+ top (oget box "height"))))
    (let ((at (or *at* (cons (/ (+ left right) 2) (/ (+ top bottom) 2)))))
      (setf *at* (cons (max left (min (- right 1) (+ (car at) dx))) (max top (min (- bottom 1) (+ (cdr at) dy))))
            *moved* t))))

(defun nudge-look (dx dy)
  (when (and *touch-mode* *may-lock*)
    (incf *dx* (max -150 (min 150 dx)))
    (incf *dy* (max -150 (min 150 dy)))))

(defun touch-mode-p () *touch-mode*)

(defun set-touch-mode (on)
  (release-virtual)
  (setf *touch-mode* on)
  (when (and on (locked-p)) ((oget #j:document "exitPointerLock"))))

(defun report-in (width height)
  "Say that presses are to be reported in WIDTH by HEIGHT: the size the screen
target was declared at, which is the size the server hit-tests in."
  (setf *reported* (cons width height)))

(defun %reported-size ()
  (if *reported*
      (values (car *reported*) (cdr *reported*))
      (values (oget *canvas* "width") (oget *canvas* "height"))))

(defun %reported (client-x client-y)
  "CLIENT-X CLIENT-Y on the page, as a point in the pixels presses are reported
in. See the package note on the two divisions."
  (let ((box ((oget *canvas* "getBoundingClientRect"))))
    (multiple-value-bind (in-w in-h) (%reported-size)
      (let* ((shown-w (oget box "width"))
             (shown-h (oget box "height"))
             (across (if (> shown-w 0) (/ in-w shown-w) 1))
             (down (if (> shown-h 0) (/ in-h shown-h) 1)))
        (values (* across (- client-x (oget box "left")))
                (* down (- client-y (oget box "top"))))))))

(defun pointer-dx () *dx*)
(defun pointer-dy () *dy*)
(defun buttons () *buttons*)

(defun send-look ()
  "Send accumulated pointer movement once per frame. UI ownership suppresses
both local prediction and server updates."
  (when (or (/= *dx* 0.0) (/= *dy* 0.0))
    (when *may-lock*
      (send (look :dx *dx* :dy *dy* :buttons *buttons* :seq (turn *dx* *dy*))))
    (setf *dx* 0.0 *dy* 0.0)))

(defun send-hover ()
  "Where the loose pointer is, once a frame and only when it moved, while the
server has said the pointer is the player's: a menu, or a front. Under the lock
there is no cursor, and with the lock permitted the server is not drawing one.

AN ACT UNDER A NAME NO KEYBOARD HAS, like the unlock in %WATCH-LOCK, so the
schema hash stays where it is."
  (when (and *moved* *at* (or *free-cursor* (and (not *locked*) (not *may-lock*))))
    (setf *moved* nil)
    (multiple-value-bind (x y) (%reported (car *at*) (cdr *at*))
      (send (act :name "hover" :down nil :x x :y y)))))

(defun release-held ()
  (release-virtual)
  (dolist (code *held*)
    (send (act :name code :action (action-of code) :down nil :x 0.0 :y 0.0)))
  (setf *held* '()
        *down* (new #j:Object)))

(defun %release-input ()
  (setf *dx* 0.0 *dy* 0.0 *buttons* 0 *warped* nil)
  (release-held)
  (send (act :name "unlock" :down nil :x 0.0 :y 0.0)))

(defun %watch-focus ()
  ((oget #j:window "addEventListener") "blur"
   (lambda (event) (declare (ignore event)) (%release-input)))
  ((oget #j:document "addEventListener") "visibilitychange"
   (lambda (event)
     (declare (ignore event))
     (when (clbool (oget #j:document "hidden")) (%release-input)))))

(defun may-lock-p () *may-lock*)

(defun accept-grab (parsed)
  "Who owns the mouse, as the server has just decided.

Leaving the lock and not merely refusing the next one: the menu that made the
server say this is a menu the player has to be able to point at, and a page that
kept the lock it already had would show them a drawn pointer that never moves.

AND TAKING IT BACK, WHICH IS THE HALF THAT WAS MISSING. Granting used to set the
permission bit and stop, leaving the lock itself to the next click on the canvas
-- and the click that closed the menu is a round trip in the past by the time
this arrives, so that next click had to be a SECOND one. The player pressed
RESUME, got no mouse, and had to click again in a window that was still showing
them an arrow. Asking here costs one refused promise in the worst case: the
gesture that pressed RESUME is seconds fresh, which is inside the activation
Chrome wants, and %ASK-FOR-LOCK already answers a refusal with a note and the
click path below is still there to catch it.

NOT WHEN THE PAGE IS ALREADY LOCKED, because a server that sends GRAB on a tick
rather than on a change would otherwise ask on every one of them."
  (setf *may-lock* (and (grab-lock parsed) t))
  (if *may-lock*
      (unless (or *touch-mode* (locked-p)) (ask-for-lock))
      (progn
        (release-virtual)
        (setf *moved* t)
        (when (locked-p) ((oget #j:document "exitPointerLock")))))
  (when *on-grab* (funcall *on-grab*)))

(defun %watch-lock ()
  "Follow the pointer lock, and tell the server when the mouse came back.

THE SERVER IS TOLD THE MOUSE CAME BACK. It is the only thing that happens to this
page which the other image cannot work out for itself: the server knows when IT
took the lock away, because it sent the GRAB that did it, and has no way at all
of hearing about the two cases where the browser took it -- Escape, and the
window losing focus.

ESCAPE IS THE REASON THIS EXISTS. A game that binds a pause key to Escape is
fighting the browser for it: the browser reserves it to leave pointer lock and
may or may not deliver the keydown, so the player presses Escape, loses the
mouse, and gets no menu. Sent as an unlock instead, the two stop competing --
leaving the lock IS the event, whichever key did it, and a game opens its menu
on that rather than on a key it has to win a fight for.

AN ACT AND NOT A FRAME OF ITS OWN, under a name no keyboard has. An ACT already
carries a name, a state and no action, and LISP-GRAPHICS/WIRE/SCENE already says a key
nobody bound arrives with its code and no action rather than being swallowed. A
new frame type would move the schema hash and make every built client older
than this one refuse to talk.

For LOCK-FOR-DRAG, flush motion accumulated before capture and discard
only a matching cursor warp. FINISH-DRAG keeps held keys across release.
Ordinary capture still resets the deltas on gain. See *WARPED*."
  ((oget #j:document "addEventListener") "pointerlockchange"
   (lambda (event)
     (declare (ignore event))
     (setf *locked* (locked-p))
     (cond (*locked*
            (when *drag-lock* (send-look))
            (setf *warped* t *dx* 0.0 *dy* 0.0))
           (*finishing-drag*
            (setf *finishing-drag* nil *warped* nil *drag-lock* nil))
           (t
            (setf *drag-lock* nil)
            (%release-input)))))
  ((oget *canvas* "addEventListener") "click"
   (lambda (event)
     (declare (ignore event))
     (when (and *may-lock* (not *touch-mode*) (not (locked-p))) (ask-for-lock)))))

(defun %bit (event) (let ((b (oget event "button"))) (cond ((= b 0) 1) ((= b 2) 2) ((= b 1) 4) (t 0))))
(defun %button (event)
  (let ((b (oget event "button"))) (cond ((= b 2) "right") ((= b 1) "middle") (t "left"))))
(defun %press-at (event)
  (cond ((and *locked* *free-cursor* *at*) (%reported (car *at*) (cdr *at*)))
        (*locked* (multiple-value-bind (in-w in-h) (%reported-size) (values (/ in-w 2) (/ in-h 2))))
        (t (%reported (oget event "clientX") (oget event "clientY")))))

(defun %watch-pointer ()
  "A LOCKED CLICK IS A CLICK AT THE CENTRE, and not at the last place the
cursor happened to be standing.

CLIENTX STOPS MOVING UNDER THE LOCK -- that is what the lock IS -- so
every press for the rest of the session reported whatever coordinate
the player last resumed, paused or alt-tabbed at. It was a corner more
often than not, because the button that gives the mouse back is in one.
What the player is actually pointing at while locked is the middle of
the picture: there is no cursor, and the middle is where a game draws
the thing that stands in for one.

SAID HERE ONCE RATHER THAN DODGED BY EVERY LAYER. HORROR/UI/KIT's
ANCHORED carries a note about declining the pointer because \"a click
carries whatever coordinates the cursor was last at and means nothing\"
-- which was one overlay opting out of a fact this file should have
stated. It states it."
  ((oget #j:window "addEventListener") "mousemove"
   (lambda (event)
     (if *locked*
         (let ((mx (oget event "movementX"))
               (my (oget event "movementY")))
           (cond ((and *warped* (%warp-p mx my)) nil)
                 ((or (> (abs mx) +bolt+) (> (abs my) +bolt+)) nil)
                 ((and *free-cursor* (zerop (logand (logior *buttons* (oget event "buttons")) 3)))
                  (%nudge-cursor mx my))
                 (t (setf *dx* (+ *dx* mx)
                          *dy* (+ *dy* my)))))
         (setf *at* (cons (oget event "clientX") (oget event "clientY"))
               *moved* t))))
  ((oget #j:window "addEventListener") "mousedown"
   (lambda (event)
     ((oget event "preventDefault"))
     (setf *buttons* (logior (oget event "buttons") (%bit event)))))
  ((oget #j:window "addEventListener") "mouseup"
   (lambda (event) (setf *buttons* (logand (oget event "buttons") (- 7 (%bit event))))))
  ((oget #j:window "addEventListener") "selectstart"
   (lambda (event) ((oget event "preventDefault"))))
  ((oget #j:window "addEventListener") "dragstart"
   (lambda (event) ((oget event "preventDefault"))))
  ((oget *canvas* "addEventListener") "pointerdown"
   (lambda (event)
     (unlock-audio)
     (multiple-value-bind (x y) (%press-at event)
       (send (act :name "pointer" :action (%button event) :down t :x x :y y :seq (lisp-graphics/client/skin:frame-shown))))))
  ((oget *canvas* "addEventListener") "pointerup"
   (lambda (event)
     (unless (and *locked* (not *free-cursor*))
       (multiple-value-bind (x y) (%press-at event)
         (send (act :name "pointer" :action (%button event) :down nil :x x :y y)))))))
(defun %ours-p (code event)
  "Whether this page should stop the browser acting on CODE as well as hearing
about it.

ONLY A KEY THE MAP CLAIMS. An unbound key is still reported -- that is this
file's own rule -- but reporting it is not a reason to take it away from the
browser, and a page that cancelled every keystroke would be a page that has
decided it owns the machine.

NEVER ESCAPE. It is how a player leaves pointer lock and how they get back to
the browser, and %WATCH-LOCK is built on their being able to: leaving the lock
IS the event a game opens its menu on.

AND NEVER WITH COMMAND OR CONTROL DOWN. Cmd-W, Cmd-Q, Ctrl-T and the rest arrive
here as an ordinary keydown carrying a code the map may well claim -- W, Q and T
are all somebody's binding -- and swallowing those is a page that cannot be
closed with the keyboard. The modifier is what tells the two apart; the code
cannot."
  (and (action-of code)
       (not (string= code "Escape"))
       (not (clbool (oget event "metaKey")))
       (not (clbool (oget event "ctrlKey")))))

(defvar *editing* nil)
(defvar *controls* nil)
(defun editing (frame) (setf *controls* t *editing* (clbool (oget frame "active"))))
(defun send-text (kind value)
  (send (act :name kind :action (clstring value) :down t :x 0.0 :y 0.0)))

(defun %watch-keys ()
  (on "editing" #'editing)
  ((oget #j:window "addEventListener") "compositionupdate"
   (lambda (event) (when *editing* (send-text "composition" (oget event "data")))))
  ((oget #j:window "addEventListener") "compositionend"
   (lambda (event) (when *editing* (send-text "text" (oget event "data")))))
  ((oget #j:window "addEventListener") "keydown"
   (lambda (event)
     (let ((code (clstring (oget event "code"))))
       (cond ((and (or (clbool (oget event "ctrlKey"))
                       (clbool (oget event "metaKey")))
                   (not (member code '("ControlLeft" "ControlRight" "MetaLeft" "MetaRight")
                                :test #'string=)))
              (%release-input))
             (t
              (when (and *editing* (not (clbool (oget event "isComposing")))
                         (not (clbool (oget event "altKey")))
                         (= 1 (oget (oget event "key") "length")))
                (send-text "text" (oget event "key")))
              (when (or *editing* (and *controls* (string= code "Tab")) (%ours-p code event)) ((oget event "preventDefault")))
              (unless (clbool (oget event "repeat"))
                (when (member code *held* :test #'string=) (let-go code))
                (setf *held* (cons code (remove code *held* :test #'string=)))
                (send (act :name code :action (hold code)
                           :down t :x 0.0 :y 0.0))))))))
  ((oget #j:window "addEventListener") "keyup"
   (lambda (event)
     (let ((code (clstring (oget event "code"))))
       (let ((action (if (member code *held* :test #'string=)
                         (let-go code) (action-of code))))
         (setf *held* (remove code *held* :test #'string=))
         (send (act :name code :action action
                    :down nil :x 0.0 :y 0.0)))))))

(defun watch-input (canvas)
  "Hang the keyboard, the pointer and the lock off CANVAS, and take the map.

THE KEYMAP HANDLER IS REGISTERED HERE AND NOT IN RUN.LISP, because the table it
fills is this file's and nothing else reads it. A game with an input verb of its
own registers its own handler the same way."
  (setf *canvas* canvas *target* canvas)
  (on "keymap" #'accept-keymap)
  (%watch-keys)
  (%watch-pointer)
  (%watch-lock)
  (%watch-focus))
