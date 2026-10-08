(defpackage #:lge2/game/serve
  (:use #:cl #:lge2/game/protocol)
  (:import-from #:lge2/game/declare #:screen-pair #:moved)
  (:import-from #:lge2/game/looks #:acked #:note-look #:forget-acked)
  (:shadow #:restart)
  (:local-nicknames (#:d #:lge2/data)
                    (#:phase #:lge2/run/phase)
                    (#:build #:lge2/build/client)
                    (#:fault #:lge2/run/fault)
                    (#:actors #:lge2/run/actors)
                    (#:sock #:lge2/serve/socket)
                    (#:asset #:lge2/serve/asset)
                    (#:registry #:lge2/gl/registry)
                    (#:program #:lge2/gl/program)
                    (#:picture #:lge2/gl/texture)
                    (#:geometry #:lge2/gl/mesh)
                    (#:pass #:lge2/gl/pass)
                    (#:shader #:lge2/gl/shader)
                    (#:widgets #:lge2/ui/screen)
                    (#:sound #:lge2/audio/sound)
                    (#:emitter #:lge2/audio/emitter)
                    (#:space #:lge2/audio/space)
                    (#:mix #:lge2/audio/mix)
                    (#:keymap #:lge2/game/keymap)
                    (#:wire-graph #:lge2/wire/render)
                    (#:wire-shaders #:lge2/wire/shaders)
                    (#:wire-mesh #:lge2/wire/mesh)
                    (#:wire-texture #:lge2/wire/texture)
                    (#:wire-sound #:lge2/wire/sound)
                    (#:wire-space #:lge2/wire/space)
                    (#:wire-keymap #:lge2/wire/keymap)
                    (#:wire-uniforms #:lge2/wire/uniforms)
                    (#:wire-view #:lge2/wire/view)
                    (#:shake #:lge2/wire/handshake)
                    (#:frame #:lge2/wire/frame)
                    (#:jzon #:com.inuoe.jzon))
  (:documentation "Starting, stopping, greeting and resending: everything that is
the same in every game.

THE ORDER A CLIENT CAN ACCEPT DECLARATIONS IN IS THE ENGINE'S TO KNOW. It is a
partial order and it is not obvious -- programs before the graph because a pass
names one, textures before the graph because a pass binds one, the graph before
meshes and draws because both name a layout the graph carries -- and every
example in this tree reconstructed it by hand out of a ten line docstring. The
receiving side reports a frame that arrives early and drops it, so getting it
wrong is a correct complaint about an ordering the author should never have been
holding.

A REDEFINITION RESENDS BY ITSELF. Every registry announces a change and this file
listens once, for the whole engine, so a game writes no callback and keeps no
list of its own class names. The listener sends the declaration that changed and
not the whole world, except where the frame is already whole: the graph frame
carries layouts, targets and passes together, so any of the three resends it.")
  (:export #:start #:stop #:restart #:current #:resend #:*game* #:acked))
(in-package #:lge2/game/serve)

(defvar *game* nil
  "The game this image is running, or NIL. One, because there is one socket and
one actor system, and a second game would be a second engine.")

(defparameter +listener+ :lge2-game
  "The name this file's registry listener registers under. Named so a game may
unwatch it deliberately, and so registering twice replaces rather than doubles.")

(defun current () *game*)

(defun %offer (id frame key &optional force)
  "One frame to one client that can draw, under KEY. What a tick's per-client
send is, on the terms BROADCAST has always had: a client that cannot draw yet is
not sent to."
  (when (sock:drawing-p id)
    (sock:send-to id frame :key key :force force)))

(defun %send-owned (id &optional force)
  "What the client called ID alone holds: its own keymap, its own emitters, and
its screens packed with the shared ones.

AFTER DECLARED, which sent everybody's. The keymap frame lands in the one slot a
client has for one, so a client with no map of their own is offered the bytes
the greeting just sent and the echo drops them; the same goes for a screen pack
with nothing owned in it."
  (sock:send-to id (keymap:frame id) :key wire-keymap:+keymap-key+ :force force)
  (dolist (pair (emitter:frames id))
    (sock:send-to id (cdr pair) :key (car pair) :force force))
  (dolist (frame (widgets:frames id))
    (let ((pair (screen-pair frame)))
      (sock:send-to id (cdr pair) :key (car pair) :force force))))

(defmethod greet ((game game) id)
  (dolist (pair (declared game))
    (sock:send-to id (cdr pair) :key (car pair)))
  (%send-owned id))

(defun resend (&optional (game *game*))
  "Send every declaration to everyone, in order.

The blunt instrument, and the one to reach for from a REPL after changing several
things at once. A single redefinition does not need it: the registry listener
sends the one frame that moved.

FORCED, WHICH IS WHAT MAKES IT BLUNT. Everything else the engine sends is dropped
when the client is already holding those bytes. This is the call an author
reaches for when they doubt exactly that -- when a page has been left open
through a restart, or a frame was written to a socket and never handled -- and a
blunt instrument that quietly sent nothing would be no instrument. Forced rather
than unkeyed, because a forced send is still remembered: the world goes out
whole, and the tick behind it is compared against what actually landed rather
than against what the client held before."
  (when (and game sock:*server*)
    (dolist (pair (declared game))
      (sock:broadcast (cdr pair) :key (car pair) :force t))
    (dolist (id (sock:ids))
      (when (sock:drawing-p id) (%send-owned id t)))
    t))

(defun %resend (kind name)
  "One registry's change, as the frame that carries it.

KEYMAPS GO PER CLIENT, because a map may be one client's: see LGE2/GAME/KEYMAP:USE.
A client with no map of their own is offered the current one and the echo
decides, which is what the broadcast did one comparison at a time.

A SPACE SENDS ITSELF AND NOT THE TABLE OF THEM, unlike a sound, because a space
is declared one at a time and carries an impulse response that is tens of
kilobytes behind its own URL. Only a NEW RESPONSE arrives here: a wet level
moving is a state a game sends on its tick and not a redefinition, which is why
LGE2/AUDIO/SPACE notifies for one and not the other -- otherwise walking through
a doorway would resend every room in the building sixty times a second and say
so in the log each time.

WIDGETS GO PER CLIENT AND KEYED, and both are new. A screen may be one client's
-- see LGE2/UI/SCREEN -- so the pack is built for each viewer; and a draw list
has a key the client files it under, so a screen that did not change is a string
comparison and not a resend. Unkeyed, every forget of anything put every screen
on every socket. AND ONLY TO WHOEVER SEES IT: NAME is the registry key, which
carries the owner of an owned screen; a shared screen goes to everyone and one
player's menu goes to that player. Repacking every viewer for every change was
quadratic in the players.

LAYOUT, TARGET AND PASS ALL SEND THE SAME FRAME, because the graph is declared as
one thing and a client holding a new pass against an old layout holds two
descriptions of one world. A program change sends the shaders frame and the graph
with it, for the same reason: a pass names a program and the two must move
together.

A FONT SENDS NOTHING AND THAT IS NOT AN OVERSIGHT. A font is metrics, and metrics
are what the server measures and wraps with before it packs a single row: the
browser is handed quads and an atlas and never learns what a glyph is. Its sheet
is a texture and travels as one, under its own arm.

A KEYMAP SENDS WHICHEVER MAP IS CURRENT AND NOT THE ONE THAT CHANGED. A game
may hold several and only one is on the wire, so what a redefinition means is
that the current map may now be different from what the browser has -- which is
true whether the map that moved was the current one, or the change was a game
switching to another. Sending the current one covers both and costs a few
hundred bytes; deciding here which case it was would mean this file knowing
which of the two things a keymap notification can be.

A SOUND SENDS THE WHOLE SOUND TABLE, because the table is declared as one frame.
It is names, buses, gains, intervals and URLs and it is smaller than a single mip
level, so there is nothing to save by sending one entry, and the client rebuilds
its table from it without disturbing a bus the player has already turned.

AN ASSET SENDS NOTHING BY ITSELF, and answering NIL is how it says so. It is
octets behind a URL and no client is told about it directly: the declaration
that owns those octets registers a moment later and its frame carries the URL,
so a send here would be a frame about bytes ahead of the frame that says what
they are for.

A WIDGET SENDS EVERY SCREEN AND NOT THE ONE THAT MOVED. A draw list is keyed on
the client by its pass and its mesh and replaces what was there, and every
widget primitive is drawn against one quad, so one screen's frames would erase
another's. LGE2/UI/SCREEN:FRAMES packs them together for that reason and is
already the cheapest thing that is correct: what a menu costs is its own rows.
This arm covers a widget being declared as well as a screen being declared,
which is right -- a new prop on a widget changes what its trees draw as.

EVERY FRAME HERE CARRIES THE KEY OF THE SLOT IT LANDS IN, and this is the path
that pays for it. A redefinition is what an author does over and over, and most
of the time what comes out the far end is the bytes that were already there: a
buffer saved re-evaluates every declaration in it, and a re-evaluated DEFPROGRAM
sends the graph frame from this arm and again from every pass that named the
program. Keyed, the second of any pair of identical frames is a string
comparison. Measured in make bench: five evaluations of one unchanged DEFTEXTURE
went from five frames and 1,810 bytes to one and 362. Nothing is filtered, nothing is
thresholded, and nothing decides for the author which of their declarations are
too expensive to be live -- the frame is built either way, and it is the socket
that is spared.

The keys are the wire's own and not spelled here. A client holds one graph, one
shader table, one sound table and one keymap, and it holds a mesh and a picture
under their names; LGE2/SERVE/ECHO says what happens to a picture that sends a
key finer than that, which is that the drop and the redeclaration cancel and the
card keeps geometry the server believes it took back.

Answers whether anything went, because the line %LISTEN prints says a
declaration was resent and it should only say that when one was."
  (case kind
    ((:layout :target :pass)
     (sock:broadcast (pass:frame) :key wire-graph:+graph-key+) t)
    (:program (sock:broadcast (program:frame) :key wire-shaders:+shaders-key+)
              (sock:broadcast (pass:frame) :key wire-graph:+graph-key+)
              t)
    (:mesh (moved (geometry:named name) (wire-mesh:mesh-key name) "a mesh"
                   (lambda () (geometry:frame name))
                   (lambda () (geometry:unmesh-frame name))))
    (:texture (moved (picture:named name) (wire-texture:texture-key name)
                      "a texture"
                      (lambda () (picture:frame name))
                      (lambda () (picture:untexture-frame name))))
    (:font nil)
    (:keymap (dolist (id (sock:ids) t)
               (%offer id (keymap:frame id) wire-keymap:+keymap-key+)))
    (:sound (sock:broadcast (sound:frame) :key wire-sound:+sounds-key+) t)
    (:space (moved (space:named name) (wire-space:space-key name) "a space"
                    (lambda () (space:frame-of (space:named name)))
                    (lambda () (wire-space:space :name name :stop t))))
    (:asset (sock:broadcast (asset:frame) :key shake:+loading-key+) nil)
    (:widget (let ((any nil)
                   (viewers (widgets:viewers-of name)))
               (dolist (id (if (eq viewers :all) (sock:ids) viewers) any)
                 (when (member id (sock:ids) :test #'equal)
                   (dolist (frame (widgets:frames id))
                     (let ((pair (screen-pair frame)))
                       (setf any t)
                       (%offer id (cdr pair) (car pair))))))))
    (t (format t "~&; nothing resends a ~(~a~), so ~a changed and no client ~
                  heard. Add an arm to %RESEND~%"
               kind name)
       nil)))

(defun %listen ()
  "Resend whatever changed, and say what went.

NOTHING IS FILTERED ON SIZE. A redefinition is a network event, and an author
who cannot see that a keystroke was one will wonder why the page stutters when
they save. Saying which declaration moved is what makes that visible without
deciding for them which ones are too expensive to be live. What it says is what
went: a frame the client was already holding is not resent and this line is not
printed for it."
  (registry:watch
   +listener+
   (lambda (kind name)
     (when (and *game* sock:*server*)
       (when (%resend kind name)
         (format t "~&; resent ~(~a~) ~a~%" kind name))))))

(defparameter +inbound+ '("look" "act")
  "The frames a client builds that the engine knows about.

A game answers all of them through one ACT method and dispatches on the type
itself, rather than registering a socket handler per verb. A game with a verb of
its own still calls SOCK:ON directly; this is the floor and not a ceiling.")

(defun %serve (game)
  "Hang the greet and the inbound frames off the socket, then open it.

Both go through the generic and not through a closure over a method, so
redefining GREET or ACT at the REPL reaches the next client and the next frame.

THE ASSET ROUTE IS TAKEN HERE AND NOT LEFT TO THE GAME. A declaration over
LGE2/GL/BULK:*LIMIT* octets sends a URL instead of its bytes whatever the game
did, so a game that had to remember to serve them would be a game whose big
textures 404 until it did."
  (asset:serve)
  (setf sock:*on-join*
        (lambda (id) (fault:attempt (lambda () (greet game id)) "greeting")))
  (dolist (type +inbound+)
    (sock:on type
             (lambda (id frame)
               (when (string= type "look") (note-look id frame))
               (fault:attempt (lambda () (act game id frame)) "a client frame"))))
  ;; NOT :CHECK-CLIENT HERE. START has already asked, before it built anything and
  ;; where the answer could still offer a restart. SOCK:START keeps the parameter
  ;; for whoever calls it without a game.
  (sock:start :port (port-of game) :address (address-of game) :check-client nil))

(defun %shading (game)
  "Every pass's uniform values, as the game says where to find them.

ONE FRAME PER OBJECT PER TICK, WHATEVER READS IT. Every client is asked where
each pass's uniforms come from; the passes that answer the same object share one
frame under one key named by that set of passes, built and stringified once per
distinct object per tick and compared per client. Four passes reading the world
used to be the world's block four times whenever a light moved.

Silent when a game declares none, which is most of them: the engine's own five
uniforms cover a game that only needs a camera and a clock.

KEYED BY PASS, WHICH IS WHERE THEY LAND. This goes out on every tick whether a
slot moved or not -- that is the point of it, since it means SETF on a shader
entity's slot from a REPL is visible on the next frame with no verb to remember
-- and a game whose fog colour was set once and left otherwise pays for that
convenience sixty times a second forever. Built every tick either way, because
building the frame is how the engine finds out whether the slot moved."
  (let ((built '()))
    (dolist (id (sock:ids))
      (when (sock:drawing-p id)
        (dolist (group (%by-object (shading-for game id)))
          (let* ((had (assoc group built :test (lambda (a b)
                                                 (and (eq (car a) (car b))
                                                      (equal (cdr a) (cdr b))))))
                 (pair (if had
                           (cdr had)
                           (let* ((two (fault:attempt
                                        (lambda ()
                                          (multiple-value-list
                                           (shader:uniforms-frame (cdr group)
                                                                  (car group))))
                                        "an object's uniforms"))
                                  (pair (and two
                                             (cons (jzon:stringify (first two))
                                                   (jzon:stringify (second two))))))
                             (push (cons group pair) built)
                             pair))))
            (when pair
              (sock:send-text-to id (cdr pair)
                                 :key (wire-uniforms:rows-key (cdr group)))
              (sock:send-text-to id (car pair)
                                 :key (wire-uniforms:uniforms-key (cdr group))))))))))

(defun %by-object (pairs)
  "PAIRS of (pass . object) as (object . passes), one entry per object in the
order it was first named, the passes in the order they named it."
  (let ((groups '()))
    (dolist (pair pairs (nreverse groups))
      (let ((group (assoc (cdr pair) groups)))
        (if group
            (setf (cdr group) (append (cdr group) (list (car pair))))
            (push (cons (cdr pair) (list (car pair))) groups))))))

(defun %step (game seconds)
  "The game's tick, and then whatever its shaders are holding.

After and not before: a tick that moves a fog colour should have the frame carry
where it moved to, not where it was."
  (sock:sweep-idle)
  (forget-acked)
  (tick game seconds)
  (%shading game))

(defun %tick (game)
  "Register the tick, calling the generic rather than closing over a function.

THIS IS THE LIVENESS OF EVERY GAME'S OWN CODE. REPEAT calls what it is handed on
every firing, so a closure over #'TICK would hold the method as it was when START
ran and a redefinition would change nothing. Calling TICK through the generic
means C-c C-c on a method is in effect on the next frame, with nothing to
re-register."
  (actors:repeat (/ 1.0 (rate-of game))
                 (lambda (seconds) (%step game seconds))
                 :as :lge2-game
                 :what (format nil "~a's tick" (name-of game))))

(defun start (class &rest initargs &key port rate &allow-other-keys)
  "Make an instance of CLASS, set it up, and serve it.

Answers the game. Starting when one is already running stops it first, because a
REPL calls this twice by accident and the alternative is two ticks broadcasting
into one socket."
  (declare (ignore port rate))
  (when *game* (stop))
  (let ((game (apply #'make-instance class initargs)))
    ;; THE BUNDLE IS CHECKED FIRST, AND THE TWO REASONS ARE BOTH THE HANDLER-CASE
    ;; BELOW. It was checked from SOCK:START, which is inside it -- and
    ;; HANDLER-CASE UNWINDS BEFORE IT HANDLES, so every restart
    ;; BUILD:ASSERT-CURRENT offers was gone by the time the debugger opened. What
    ;; you got was a bare SIMPLE-ERROR at toplevel whose only cure was killing
    ;; the image, and the restart that rebuilds the client could not be reached
    ;; from it no matter what that function offered.
    ;;
    ;; AND IT IS BEFORE SETUP RATHER THAN AFTER IT. The check is three calls to
    ;; FILE-WRITE-DATE; SETUP is a world. Asking the cheap question second meant
    ;; horror-v2 built a 644,000 triangle compound, flooded a nav lattice, and
    ;; then refused to serve any of it because of a timestamp.
    (when (check-client-p game) (build:assert-current))
    (phase:with-phase ("~a: setting up" (name-of game))
      (setup game))
    (actors:boot)
    (%listen)
    (setf *game* game)
    (handler-case
        (progn (%serve game)
               (%tick game)
               (setf (startedp game) t))
      (error (c)
        (setf *game* nil)
        (fault:report c "starting the game")
        (stop)
        (error c)))
    (format t "~&; ~a on http://localhost:~d~%" (name-of game) (port-of game))
    game))

(defun stop (&optional (game *game*))
  "Take it all down, and take all of it down even if a step throws.

EVERY STEP RUNS. A stop that gives up halfway leaves the actor system holding a
wheel thread and a pinned tick actor, and the next START would then be starting
beside them rather than instead of them."
  (when game
    (fault:attempt (lambda () (teardown game)) "tearing the game down"))
  (fault:attempt (lambda () (actors:cancel :lge2-game)) "cancelling the tick")
  (fault:attempt (lambda () (registry:unwatch +listener+)) "unwatching")
  (fault:attempt (lambda () (asset:unserve)) "giving back the asset route")
  (fault:attempt (lambda () (sock:stop)) "stopping the socket")
  (fault:attempt (lambda () (actors:leave)) "leaving the actor system")
  (when game (setf (startedp game) nil))
  (setf *game* nil)
  t)

(defun restart (&optional (class (and *game* (type-of *game*))) &rest initargs)
  "Stop and start again, keeping the port and rate unless told otherwise.

What a REPL wants after changing something the protocol cannot make live: the
rate, which the wheel is asked for once, or a SETUP that must run from nothing."
  (let ((port (and *game* (port-of *game*)))
        (rate (and *game* (rate-of *game*))))
    (unless class
      (error "nothing is running and no class was named, so there is nothing ~
              to restart"))
    (stop)
    (apply #'start class (append initargs
                                 (when port (list :port port))
                                 (when rate (list :rate rate))))))
