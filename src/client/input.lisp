(defpackage #:lge2/client/input
  (:use #:cl #:jscl/ffi)
  (:import-from #:lge2/client/js #:+true+ #:say #:aget #:alen)
  (:import-from #:lge2/client/net #:send #:on)
  (:import-from #:lge2/client/audio #:unlock-audio)
  (:import-from #:lge2/wire/frame #:absent-p)
  (:import-from #:lge2/wire/view #:look #:grab-lock)
  (:import-from #:lge2/wire/scene #:act)
  (:import-from #:lge2/wire/keymap #:keymap-name #:keymap-keys)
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

A PRESS IS REPORTED IN CANVAS PIXELS AND NOT IN CSS PIXELS. getBoundingClientRect
answers where the element is on the page, at whatever size the page is drawing
it; the coordinates a server hit-tests with are the framebuffer's. They are the
same number only while the canvas has no CSS size at all, which is true of
lge2/serve/page today and is one stylesheet rule away from not being -- and the
failure is silent and uniform: every press lands somewhere else by a constant
factor, so a menu answers for the wrong button rather than for none. Dividing by
the rectangle costs two divisions and takes the question away.

AND ONLY ONE OF THE TWO THINGS A CLICK USED TO DO. A click asked for pointer
lock and sent a press, so a button in a widget tree grabbed the mouse every time
it was pressed. Which of the two a click is cannot be decided here: what is
under the pointer is known on the server. The GRAB frame is the server saying in
advance, and it is a bit rather than a tree because the rule this client lives
by is that it does not know what it is drawing.")
  (:export #:watch-input #:send-look #:release-held #:locked-p #:held
           #:pointer-dx #:pointer-dy #:buttons #:accept-grab #:may-lock-p
           #:accept-keymap #:action-of #:held-p #:keymap-of))
(in-package #:lge2/client/input)

(defvar *held* '())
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

(defvar *bindings* (new #j:Object)
  "Code to action, as a plain object, so that resolving a key is a property read.

An object and not an alist because this is asked on every keydown and keyup and
walked by nothing. What is stored is CL strings on both sides, which is what
makes the STRINGP guard in ACTION-OF able to tell a binding from a property the
prototype answered.")

(defvar *down* (new #j:Object)
  "Action to how many keys bound to it are held, as a plain object.

A COUNT AND NOT A FLAG, because more than one key may name one action: with a
flag, letting go of the arrow while WASD is still down would say forward had
stopped. The count is what makes HELD-P a lookup.")

(defvar *keymap* ""
  "The name of the map now held, so a page can say which one it is holding.")

(defun held () *held*)
(defun pointer-dx () *dx*)
(defun pointer-dy () *dy*)
(defun buttons () *buttons*)
(defun keymap-of () *keymap*)

(defun action-of (code)
  "What CODE is bound to in the map now held, or NIL for a key nobody bound.

STRINGP AND NOT MERELY PRESENT. A plain object answers its prototype for a name
like toString, so a key that happened to be spelled that way would resolve to a
function and be sent as one. What was stored is a string and nothing else is."
  (let ((found (oget *bindings* code)))
    (if (stringp found) found nil)))

(defun %count (action)
  (let ((n (oget *down* action)))
    (if (numberp n) n 0)))

(defun held-p (action)
  "Whether any key bound to ACTION is held.

One property read, whatever is on the keyboard. This is the question a game's
own prediction asks several times a frame, and the answer is a number that was
kept up to date at the two moments a key changed rather than recomputed here."
  (plusp (%count action)))

(defun %hold (code)
  "Count CODE as held and answer what it means, or NIL if it means nothing."
  (let ((action (action-of code)))
    (when action
      (setf (oget *down* action) (+ 1 (%count action))))
    action))

(defun %let-go (code)
  "Stop counting CODE as held and answer what it meant.

Floored at zero rather than trusted. A keyup can arrive for a key this page
never saw go down -- pressed before the tab had focus, or released after a
rebind changed what it counts towards -- and a count below zero would leave an
action held forever."
  (let ((action (action-of code)))
    (when action
      (setf (oget *down* action) (max 0 (- (%count action) 1))))
    action))

(defun %recount ()
  "Count the held keys again, under whatever map has just arrived.

O(keys held) and it runs once per rebinding, which is the trade HELD-P is
making. Counting under the old map is the alternative and it is wrong twice
over: an action that lost its key would stay held until that key was pressed and
released again, and an action that gained one would not be held by a key that is
down at this moment."
  (setf *down* (new #j:Object))
  (dolist (code *held*)
    (%hold code)))

(defun accept-keymap (parsed)
  "Take the whole map the server is shipping and resolve by it from now on.

The map arrives whole and replaces whatever was held, because a client holding
half a table has no way to know that is what it holds. An empty map is a legal
map and means every key is unbound, which is what a game with no controls has."
  (let ((bindings (new #j:Object))
        (keys (keymap-keys parsed)))
    (unless (absent-p keys)
      (dotimes (i (alen keys))
        (let ((entry (aget keys i)))
          (setf (oget bindings (clstring (oget entry "key")))
                (clstring (oget entry "action"))))))
    (setf *bindings* bindings
          *keymap* (or (keymap-name parsed) ""))
    (%recount)
    (say (concatenate 'string "keymap " *keymap*)))
  *keymap*)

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
    (send (act :name code :action (action-of code) :down nil :x 0.0 :y 0.0)))
  (setf *held* '()
        *down* (new #j:Object)))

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

(defun may-lock-p () *may-lock*)

(defun accept-grab (parsed)
  "Who owns the mouse, as the server has just decided.

Leaving the lock and not merely refusing the next one: the menu that made the
server say this is a menu the player has to be able to point at, and a page that
kept the lock it already had would show them a drawn pointer that never moves."
  (setf *may-lock* (and (grab-lock parsed) t))
  (unless *may-lock*
    (when (locked-p) ((oget #j:document "exitPointerLock")))))

(defun %watch-lock ()
  ((oget #j:document "addEventListener") "pointerlockchange"
   (lambda (event)
     (declare (ignore event))
     (setf *locked* (locked-p))
     (unless *locked*
       (setf *dx* 0.0 *dy* 0.0 *buttons* 0)
       (release-held)
       ;; AND THE SERVER IS TOLD THE MOUSE CAME BACK. It is the only thing that
       ;; happens to this page which the other image cannot work out for itself:
       ;; the server knows when IT took the lock away, because it sent the GRAB
       ;; that did it, and has no way at all of hearing about the two cases where
       ;; the browser took it -- Escape, and the window losing focus.
       ;;
       ;; ESCAPE IS THE REASON THIS EXISTS. A game that binds a pause key to
       ;; Escape is fighting the browser for it: the browser reserves it to
       ;; leave pointer lock and may or may not deliver the keydown, so the
       ;; player presses Escape, loses the mouse, and gets no menu. Sent as an
       ;; unlock instead, the two stop competing -- leaving the lock IS the
       ;; event, whichever key did it, and a game opens its menu on that rather
       ;; than on a key it has to win a fight for.
       ;;
       ;; AN ACT AND NOT A FRAME OF ITS OWN, under a name no keyboard has. An
       ;; ACT already carries a name, a state and no action, and LGE2/WIRE/SCENE
       ;; already says a key nobody bound arrives with its code and no action
       ;; rather than being swallowed. A new frame type would move the schema
       ;; hash and make every built client older than this one refuse to talk.
       (send (act :name "unlock" :down nil :x 0.0 :y 0.0)))))
  ((oget *canvas* "addEventListener") "click"
   (lambda (event)
     (declare (ignore event))
     (when (and *may-lock* (not (locked-p))) (%ask-for-lock)))))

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
     (let* ((box ((oget *canvas* "getBoundingClientRect")))
            (shown-w (oget box "width"))
            (shown-h (oget box "height"))
            (across (if (> shown-w 0) (/ (oget *canvas* "width") shown-w) 1))
            (down (if (> shown-h 0) (/ (oget *canvas* "height") shown-h) 1)))
       (send (act :name "pointer" :down t
                  :x (* across (- (oget event "clientX") (oget box "left")))
                  :y (* down (- (oget event "clientY") (oget box "top")))))))))

(defun %watch-keys ()
  ((oget #j:window "addEventListener") "keydown"
   (lambda (event)
     (unless (clbool (oget event "repeat"))
       (let ((code (clstring (oget event "code"))))
         (setf *held* (cons code (remove code *held* :test #'string=)))
         (send (act :name code :action (%hold code)
                    :down t :x 0.0 :y 0.0))))))
  ((oget #j:window "addEventListener") "keyup"
   (lambda (event)
     (let ((code (clstring (oget event "code"))))
       (setf *held* (remove code *held* :test #'string=))
       (send (act :name code :action (%let-go code)
                  :down nil :x 0.0 :y 0.0))))))

(defun watch-input (canvas)
  "Hang the keyboard, the pointer and the lock off CANVAS, and take the map.

THE KEYMAP HANDLER IS REGISTERED HERE AND NOT IN RUN.LISP, because the table it
fills is this file's and nothing else reads it. A game with an input verb of its
own registers its own handler the same way."
  (setf *canvas* canvas)
  (on "keymap" #'accept-keymap)
  (%watch-keys)
  (%watch-pointer)
  (%watch-lock))
