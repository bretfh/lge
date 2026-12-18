(defpackage #:lge2/client/input
  (:use #:cl #:jscl/ffi)
  (:import-from #:lge2/client/js #:say)
  (:import-from #:lge2/client/keys #:*held* #:*down* #:held #:keymap-of #:action-of
                #:held-p #:hold #:let-go #:accept-keymap
                #:virtual-action #:send-key #:release-virtual)
  (:import-from #:lge2/client/lock #:*target* #:ask-for-lock #:locked-p)
  (:import-from #:lge2/client/net #:send #:on)
  (:import-from #:lge2/client/audio #:unlock-audio)
  (:import-from #:lge2/wire/view #:look #:grab-lock)
  (:import-from #:lge2/client/view #:turn)
  (:import-from #:lge2/wire/scene #:act)
  (:documentation "Keys, the pointer, and the lock that makes a mouse a mouse.

Its own file because RUN.LISP was two files: the frame loop and this. They share
nothing but the socket -- the loop never reads a key and nothing here ever draws.

THIS FILE HOLDS THE ONLY TABLE OF BINDINGS THERE IS AND IT DID NOT DECIDE ANY OF
IT. A code arrives from the keymap frame paired with an action, everything
downstream asks for the action, and rebinding is a redefinition on the server
and a resend. The client never learns a new key; it is told one. horror-lge's
client/input.lisp:5-8 states it and this is the same arrangement.

BOTH GO UP AND THE CODE IS NOT DROPPED. An ACT carries the raw event.code as
well as the action it resolved to, because a code is what a rebinding screen has
to print, what a text field needs, and what a game asking about a key nobody
bound has left. A key with no binding sends its code with no action rather than
being swallowed: an unbound key is still a key somebody pressed, and a game that
wants to hear about one should not have to add a binding to be told.

HELD-P IS A LOOKUP AND NOT A WALK. horror-lge's ACT-DOWN-P maphashed every held
code for every question and was asked about eight times a frame, once per thing
the movement code wanted to know. What is kept here instead is a count per
action, so the question is one property read whatever is on the keyboard, and
the walk happens once when a map arrives rather than once per question.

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
forever and the player walks into a wall until they press it again.

A PRESS IS REPORTED IN THE PIXELS THE SCREEN WAS DECLARED IN, and neither in CSS
pixels nor in the framebuffer's. getBoundingClientRect answers where the element
is on the page, at whatever size the page is drawing it; the framebuffer is a
whole multiple of what the server declared, chosen by LGE2/CLIENT/RUN to fill
the window; and the server hit-tests in the size it declared, which is the only
one of the three it knows. So a press is divided by the rectangle and then by
the multiple, and the server never learns what size the window was -- the
failure the two divisions take away is silent and uniform: every press lands
somewhere else by a constant factor, so a menu answers for the wrong button
rather than for none. REPORT-IN is where RUN says what the declared size is.

AND ONLY ONE OF THE TWO THINGS A CLICK USED TO DO. A click asked for pointer
lock and sent a press, so a button in a widget tree grabbed the mouse every time
it was pressed. Which of the two a click is cannot be decided here: what is
under the pointer is known on the server. The GRAB frame is the server saying in
advance, and it is a bit rather than a tree because the rule this client lives
by is that it does not know what it is drawing.")
  (:export #:watch-input #:send-look #:send-hover #:release-held #:locked-p #:held
           #:pointer-dx #:pointer-dy #:buttons #:accept-grab #:may-lock-p
           #:lock-for-drag #:finish-drag
           #:report-in
           #:accept-keymap #:action-of #:held-p #:keymap-of
           #:virtual-action #:send-key #:release-virtual #:nudge-look
           #:touch-mode-p #:set-touch-mode #:*on-grab* #:*free-cursor* #:cursor-at))
(in-package #:lge2/client/input)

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

;; Opt-in for games that alternate a native cursor and short relative
;; drags. A deliberate end of a drag must not release movement keys.
(defvar *drag-lock* nil)
(defvar *finishing-drag* nil)

(defun lock-for-drag ()
  (when (and *may-lock* (not (locked-p)))
    (setf *drag-lock* t)
    (let ((lge2/client/lock:*inhibit-lock* nil)) (ask-for-lock))))

(defun finish-drag ()
  (when (locked-p)
    (setf *finishing-drag* t)
    (#j:document:exitPointerLock)))

(defun %warp-p (mx my)
  ;; A browser can deliver a real delta first. Reject the displacement
  ;; to the viewport centre only when it matches the previous cursor.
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
  "The accumulated pointer movement, once, if there was any.

Coalesced rather than sent per event: a browser delivers several mousemove
events between two frames and one frame per event is a hundred messages a second
saying what one could."
  (when (or (/= *dx* 0.0) (/= *dy* 0.0))
    ;; UI ownership suppresses prediction as well as authoritative LOOK frames.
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
carries a name, a state and no action, and LGE2/WIRE/SCENE already says a key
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
       (send (act :name "pointer" :down t :x x :y y)))))
  ((oget *canvas* "addEventListener") "pointerup"
   (lambda (event)
     (unless (and *locked* (not *free-cursor*))
       (multiple-value-bind (x y) (%press-at event)
         (send (act :name "pointer" :down nil :x x :y y)))))))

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

(defun %watch-keys ()
  ((oget #j:window "addEventListener") "keydown"
   (lambda (event)
     (let ((code (clstring (oget event "code"))))
       (cond ((and (or (clbool (oget event "ctrlKey"))
                       (clbool (oget event "metaKey")))
                   (not (member code '("ControlLeft" "ControlRight" "MetaLeft" "MetaRight")
                                :test #'string=)))
              (%release-input))
             (t
              (when (%ours-p code event) ((oget event "preventDefault")))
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
