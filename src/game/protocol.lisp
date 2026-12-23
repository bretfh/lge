(defpackage #:lge2/game/protocol
  (:use #:cl)
  (:documentation "What a game is, as generics a game defines methods on.

A GAME IS A CLASS AND NOT A PACKAGE OF FUNCTIONS, and the reason is liveness
rather than taste. A generic is looked up at every call, so a method redefined at
the REPL is in effect on the next frame with nothing to re-register and nothing
to remember. The shape this replaces closed over a function object: a game's
START handed REPEAT the value of #'TICK, so redefining TICK changed nothing while
everything TICK called updated immediately. That is the worst kind of staleness,
because the parts that work convince you the part that does not is somewhere
else.

Everything in this file has a default, and the defaults are the whole point. The
three examples in this tree independently wrote the same START, the same STOP and
the same RESHADE, and the same partial order for greeting a joiner -- an order
the engine knows completely and made every author reconstruct out of a docstring.
A game should have to say only what is different about it.

Nothing here mentions the ECS. A game builds its frames from components, from a
struct, from a closure or from nothing at all, and no part of this file may
assume which.")
  (:export #:game #:network-host #:host-of #:name-of #:port-of #:address-of #:rate-of #:startedp #:check-client-p
           #:setup #:greet #:tick #:teardown #:act #:declared #:shading #:shading-for))
(in-package #:lge2/game/protocol)

(defclass network-host ()
  ((name :initarg :name :reader name-of :initform "game")
   (port :initarg :port :reader port-of :initform 8080)
   (address :initarg :address :reader address-of :initform "127.0.0.1"
            :documentation "Where the socket listens. \"0.0.0.0\" is every interface.")
   (rate :initarg :rate :reader rate-of :initform 60)
   (check-client :initarg :check-client :reader check-client-p :initform t)
   (started :initform nil :accessor startedp))
  (:documentation "Configuration and lifetime of a network presentation.

RATE is read once, when the tick is registered, because the wheel is asked for a
period and not for a predicate. Changing it takes a restart and that is the only
thing in this protocol that does.

CHECK-CLIENT REFUSES TO SERVE A BUNDLE OLDER THAN ITS SOURCES, and a game should
leave it alone. It is an initarg only because a harness exercising the server
half has no browser to be stale against, and being unable to test the lifecycle
because somebody is mid-edit on a wire file is a worse failure than the one the
gate exists to catch."))
(setf (documentation 'name-of 'function) "Return the game's display name, defaulting to game."
      (documentation 'port-of 'function) "Return the configured HTTP port of the game server."
      (documentation 'address-of 'function) "Return the interface address used by the game server. The default listens on loopback."
      (documentation 'rate-of 'function) "Return the target tick frequency in hertz. Restart the game to apply a new rate."
      (documentation 'startedp 'function) "True while this instance has started and has not been stopped."
      (documentation 'check-client-p 'function) "True when startup checks that compiled browser assets are current.")

(defclass game (lge2/core:scene)
  ((host :initarg :host :reader host-of))
  (:documentation "Compatibility root for scenes served by the browser host."))
(setf (documentation 'host-of 'function) "Return the network presentation owned by this game.")

(defmethod initialize-instance :after ((scene game)
                                       &key (name "game") (address "127.0.0.1")
                                         (port 8080) (rate 60) (check-client t))
  (unless (slot-boundp scene 'host)
    (setf (slot-value scene 'host)
          (make-instance 'network-host :name name :address address :port port
                         :rate rate :check-client check-client))))
(defmethod name-of ((scene game)) (name-of (host-of scene)))
(defmethod address-of ((scene game)) (address-of (host-of scene)))
(defmethod port-of ((scene game)) (port-of (host-of scene)))
(defmethod rate-of ((scene game)) (rate-of (host-of scene)))
(defmethod check-client-p ((scene game)) (check-client-p (host-of scene)))
(defmethod startedp ((scene game)) (startedp (host-of scene)))
(defmethod (setf startedp) (value (scene game))
  (setf (startedp (host-of scene)) value))

(defmethod print-object ((g game) stream)
  (print-unreadable-object (g stream :type t)
    (format stream "~a on ~d at ~dhz~:[ (stopped)~;~]"
            (name-of g) (port-of g) (rate-of g) (startedp g))))

(defgeneric setup (game)
  (:documentation "Declare everything the game draws with: layouts, programs,
shader entities, textures, meshes, targets and passes.

Called once, before the socket opens, so that a client connecting on the first
millisecond is greeted with a complete world rather than a partial one.")
  (:method ((game game))
    (error "~a defines no SETUP method, so it has declared nothing to draw. A ~
            game must at least declare a program and a pass"
           (type-of game))))

(defgeneric greet (game id)
  (:documentation "Everything a newly agreed client needs, in the order the
client can accept it.

The default sends every declaration and is almost always what a game wants; a
game with per-tick state calls CALL-NEXT-METHOD and then sends its own first view
and draw list. Overriding without calling it means reconstructing an ordering the
engine already knows, which is the mistake this protocol exists to stop.

The default lives in lge2/game/serve, because this file may not know what a
frame is: a protocol that depends on the renderer cannot be the thing the
renderer is declared against."))

(defgeneric tick (game seconds)
  (:documentation "One step, handed the seconds that actually elapsed since the
last one as a SINGLE-FLOAT.

Elapsed and not the nominal period: the wheel re-arms after the body returns, so
a tick that assumes it ran on time drifts against the clock by however long it
has been taking. A firing whose predecessor has not finished is dropped rather
than queued, so this may be called with a larger number than usual and must cope
rather than assume.

REDEFINING THIS IS LIVE. It is called through the generic on every firing, so
C-c C-c on a method here is in effect on the next frame.")
  (:method ((game game) seconds)
    (declare (ignore seconds))
    nil))

(defgeneric act (game id frame)
  (:documentation "A frame the client sent, by its type.

The default says what arrived and drops it, which is the right failure: a game
that has not learned a verb yet should say so once rather than either throwing
inside a socket handler or ignoring input in silence.")
  (:method ((game game) id frame)
    (declare (ignore id))
    (format t "~&; ~a has no ACT method for a ~a frame~%"
            (type-of game) (lge2/wire/frame:frame-type frame))))

(defgeneric teardown (game)
  (:documentation "Anything the game holds that is not the engine's: a file, a
connection, a thread it made itself.

Called before the socket closes and before the actor system goes down, and called
even if something earlier in the stop sequence threw, because a teardown that only
runs on a clean stop is a teardown that never runs when it matters.")
  (:method ((game game))
    nil))

(defgeneric shading (game)
  (:documentation "What supplies each pass's declared uniforms, as a list of
(pass-name . object).

A uniform's value lives in a slot of a shader entity instance, and an instance is
the game's: the engine has no business knowing whether it is one object, one per
entity, or made fresh every frame. Naming the pairs here is how a game says where
to read them without the engine holding any of it.

Sent every tick alongside the view and the draws, because a few dozen floats cost
nothing next to a draw list and because it means SETF on a slot from the REPL is
visible on the next frame with no verb to remember. A game that would rather push
them itself defines no method here and calls SOCK:BROADCAST.")
  (:method ((game game))
    nil))

(defgeneric shading-for (game id)
  (:documentation "What supplies each pass's uniforms FOR THE CLIENT CALLED ID,
as a list of (pass-name . object).

THE CLIENT IS THE ARGUMENT SHADING NEVER HAD, and it is the whole of what a
game with more than one player needs from this file. Uniforms are sent every
tick, and until this generic they were sent by broadcast from one object per
pass -- so a torch, a brightness or a crossfade belonged to everybody at once,
and a game that sent its own per-client frames fought the broadcast for the
same key on every tick. Answering a different object per client here is how a
player has their own light; answering the same object for every client is what
the default does, and costs nothing over the broadcast: the frame is built once
per distinct object and compared per client.

The default is SHADING, so a game with one set of uniforms defines no method
here.")
  (:method ((game game) id)
    (declare (ignore id))
    (shading game)))

(defgeneric declared (game)
  (:documentation "Every declaration this game has made, in the order a client
must receive them, as a list of (key . frame).

Separate from GREET so that a resend after a redefinition can use the same order
without pretending a connected client has just arrived. The default lives in
lge2/game/serve for the same reason GREET's does.

THE KEY IS THE SLOT THE FRAME LANDS IN ON THE CLIENT, and a pair rather than a
frame because those two things travel together everywhere else in this engine
already: SHADING answers pairs, and every example's own per-tick list is pairs.
It is what lets a frame be offered rather than sent -- LGE2/SERVE/ECHO compares
what a client is holding under a key against what is about to go under it, so a
declaration a client already has costs a string comparison instead of a frame.
A method adding to this list adds pairs; the wire spells the keys, beside the
frames they name, so that neither image invents one."))

(defmethod lge2/core:enter ((g game) (host network-host)) (setup g))
(defmethod lge2/core:leave ((g game) (host network-host)) (teardown g))
(defmethod lge2/core:next-wakeup ((g game)) (/ 1.0 (rate-of g)))
(defmethod lge2/core:advance ((g game) seconds)
  (tick g seconds)
  (lge2/core:invalidate g))
(defmethod lge2/core:handle-event ((g game) event)
  (when (eq (first event) :client)
    (act g (second event) (third event))
    t))
