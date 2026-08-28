(defpackage #:lge2/game/serve
  (:use #:cl #:lge2/game/protocol)
  (:shadow #:restart)
  (:local-nicknames (#:d #:lge2/data)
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
                    (#:keymap #:lge2/game/keymap)
                    (#:wire-graph #:lge2/wire/render)
                    (#:wire-shaders #:lge2/wire/shaders)
                    (#:wire-mesh #:lge2/wire/mesh)
                    (#:wire-texture #:lge2/wire/texture)
                    (#:wire-sound #:lge2/wire/sound)
                    (#:wire-keymap #:lge2/wire/keymap)
                    (#:wire-uniforms #:lge2/wire/uniforms)
                    (#:wire-view #:lge2/wire/view)
                    (#:frame #:lge2/wire/frame))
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
  (:export #:start #:stop #:restart #:current #:resend #:*game*))
(in-package #:lge2/game/serve)

(defvar *game* nil
  "The game this image is running, or NIL. One, because there is one socket and
one actor system, and a second game would be a second engine.")

(defparameter +listener+ :lge2-game
  "The name this file's registry listener registers under. Named so a game may
unwatch it deliberately, and so registering twice replaces rather than doubles.")

(defun current () *game*)

(defmethod declared ((game game))
  "Every declaration, in the order a client can take them.

PROGRAMS, THEN TEXTURES, THEN THE GRAPH, THEN MESHES. A pass names a program and
binds a texture, so both must already be held when the graph lands; a mesh and a
draw list name a layout, and the graph is what carries layouts. The draw loop
starts when the page does and runs on every frame the browser offers, so a graph
landing one frame ahead of a texture it binds is a real pass drawing with an
unbound sampler, which reads unit zero and shows whatever the last pass left.

SOUNDS GO FIRST AND NOT LAST. Nothing in the graph depends on them, so their
place in the order is decided from the other end: a play frame names a sound the
client must already hold, and a game's SETUP or its first tick may ask for one
before a single mesh has arrived. Sending the table ahead of everything costs a
few hundred bytes and means there is no window in which a play is dropped. The
clips themselves are not in this list at all -- they are URLs the browser fetches
over HTTP, and no audio byte has ever been on this socket.

THE KEYMAP GOES AHEAD OF EVEN THAT, and for the same kind of reason read from
the same end: nothing in the graph depends on it, and a player leaning on a key
while the first mesh is still arriving should have that key mean something. It
is a few hundred bytes and there is then no window in which a press resolves to
nothing. There is always exactly one, even for a game that declared no map,
because a client holding no table and a client holding an empty one are the same
client and only one of the two can be said out loud.

WIDGETS GO LAST, BECAUSE A SCREEN IS A DRAW LIST AND NOT A DECLARATION. It names
a pass, a mesh and a layout, so every one of the four things above it has to be
held already; and unlike everything else here it is state rather than shape,
which is why a game's own first view and draw list go out after this and not
inside it. A game with no screens declared answers nothing, so this costs a game
that has no widgets exactly one NIL.

EVERY ONE IS PAIRED WITH THE KEY OF THE SLOT IT LANDS IN, and a method that adds
to this list answers pairs too. A greeting is the one send a client cannot do
without, so nothing here is ever skipped for a new arrival -- there is nothing
remembered about a client that has just connected. What the keys buy is
everything after: the tick immediately behind a greeting finds its own frames
already held and sends none of them, and the first redefinition of a declaration
this list already delivered is compared rather than sent. Unkeyed, an author
saving a buffer paid for every texture in it once per connected client no matter
how long that client had been holding it."
  (declare (ignore game))
  (append (mapcar (lambda (f) (cons wire-keymap:+keymap-key+ f)) (keymap:frames))
          (list (cons wire-sound:+sounds-key+ (sound:frame)))
          (list (cons wire-shaders:+shaders-key+ (program:frame)))
          (mapcar (lambda (it) (cons (wire-texture:texture-key (picture:name it))
                                     (picture:payload it)))
                  (picture:textures))
          (list (cons wire-graph:+graph-key+ (pass:frame)))
          (mapcar (lambda (it) (cons (wire-mesh:mesh-key (geometry:name it))
                                     (geometry:payload it)))
                  (geometry:meshes))
          (mapcar #'%screen-pair (widgets:frames))))

(defmethod greet ((game game) id)
  (dolist (pair (declared game))
    (sock:send-to id (cdr pair) :key (car pair))))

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
    t))

(defun %screen-pair (frame)
  "A screen's draw list under the key its client files it by.

READ OFF THE FRAME, WHICH IS WHAT MAKES IT SAFE. Everything else in DECLARED is
paired with a key from the name it was registered under, but a screen is not one
declaration -- LGE2/UI/SCREEN:FRAMES packs every screen together and answers one
frame a pass, plus an empty one for a pass that had rows last time and has none
now. What names those is the pass and the mesh they carry, which is exactly
LGE2/WIRE/VIEW:DRAWS-KEY's two arguments and exactly what the client files them
under. Nothing is being invented here: the wire already says this is a draw
list's identity, and this reads the two fields it is made of."
  (cons (wire-view:draws-key (frame:field-of frame "pass")
                             (frame:field-of frame "mesh"))
        frame))

(defun %moved (present key what frame-of gone-of)
  "Broadcast what a client should hold for a declaration that just changed:
FRAME-OF when PRESENT, and GONE-OF when it is not.

A FORGET IS A CHANGE AND NOBODY WAS SENDING IT. The registry says so in as many
words -- a forget notifies with the same kind and name a declaration does, and
the listener tells the two apart by looking the name up and finding nothing --
and this file did not look. It asked for the frame of a name that was no longer
there, the lookup raised, FAULT:ATTEMPT wrote it down, and nothing went. So
LGE2/GL/MESH:UNMESH-FRAME and LGE2/GL/TEXTURE:UNTEXTURE-FRAME were built, tested,
exported, and sent by nothing: dropping a mesh at a REPL deleted it here, left it
on the card, and recorded a fault where the resend should have been.

Both frames go under one key because they land in one slot. The client fills that
slot from one and empties it from the other, so a drop and a redeclaration are
two payloads under one name, and each differs from the last."
  (let ((frame (fault:attempt (lambda ()
                                (funcall (if present frame-of gone-of)))
                              what)))
    (when frame
      (sock:broadcast frame :key key)
      t)))

(defun %resend (kind name)
  "One registry's change, as the frame that carries it.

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
    (:mesh (%moved (geometry:named name) (wire-mesh:mesh-key name) "a mesh"
                   (lambda () (geometry:frame name))
                   (lambda () (geometry:unmesh-frame name))))
    (:texture (%moved (picture:named name) (wire-texture:texture-key name)
                      "a texture"
                      (lambda () (picture:frame name))
                      (lambda () (picture:untexture-frame name))))
    (:font nil)
    (:keymap (sock:broadcast (keymap:frame) :key wire-keymap:+keymap-key+) t)
    (:sound (sock:broadcast (sound:frame) :key wire-sound:+sounds-key+) t)
    (:asset nil)
    (:widget (let ((frames (widgets:frames)))
               (when frames
                 (dolist (frame frames) (sock:broadcast frame))
                 t)))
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
               (fault:attempt (lambda () (act game id frame)) "a client frame"))))
  (sock:start :port (port-of game) :check-client (check-client-p game)))

(defun %shading (game)
  "Every pass's uniform values, as the game says where to find them.

Silent when a game declares none, which is most of them: the engine's own five
uniforms cover a game that only needs a camera and a clock.

KEYED BY PASS, WHICH IS WHERE THEY LAND. This goes out on every tick whether a
slot moved or not -- that is the point of it, since it means SETF on a shader
entity's slot from a REPL is visible on the next frame with no verb to remember
-- and a game whose fog colour was set once and left otherwise pays for that
convenience sixty times a second forever. Built every tick either way, because
building the frame is how the engine finds out whether the slot moved."
  (dolist (pair (shading game))
    (let ((frame (fault:attempt
                  (lambda () (shader:uniforms-frame (car pair) (cdr pair)))
                  "a pass's uniforms")))
      (when frame
        (sock:broadcast frame :key (wire-uniforms:uniforms-key (car pair)))))))

(defun %step (game seconds)
  "The game's tick, and then whatever its shaders are holding.

After and not before: a tick that moves a fog colour should have the frame carry
where it moved to, not where it was."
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
    (setup game)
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
