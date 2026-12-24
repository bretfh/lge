(defpackage #:lisp-graphics/wire/view
  (:use #:cl #:lisp-graphics/wire/frame)
  (:documentation "Where the frame is seen from, what it draws, and what the
pointer did.

THE VIEW IS ALL THE PAGE NEEDS AND THE ENGINE STILL OWNS NO CAMERA. LOOK goes up
as pointer deltas and a view comes down. A game may build that view from
LISP-GRAPHICS/CAMERA/RIG, which knows how a pivot, a boom and a pair of angles behave, or
from a struct, an ECS component or a REPL form; whichever it is, the game holds
it. A view with a BOOM, a SHOULDER and a RISE is drawn from that far behind the
eye, to its right and above it, so a page finishing a pose orbits the pivot.

Deltas rather than an angle, because an angle would mean the browser owning the
orientation and the two images then disagreeing about it after a dropped frame.
A delta is the whole of what a pointer event knows and the client has no state
to be wrong about.

AND THE PAGE MAY HOLD A GUESS, WHICH IS NOT THE SAME AS OWNING THE ORIENTATION.
A view that carries YAW, PITCH and the SEQ of the last look the server had seen
is a view the page composes itself: the server's pose, plus every look it has
sent since that one, turned by what STEER said a pointer count is worth. The
picture turns on the frame the mouse moves and the server's answer, applying the
same arithmetic to the same deltas, agrees with it when it lands -- unless the
server refused a look, and then the page snaps back by exactly what it guessed.
The server still receives deltas and still decides. A view with no pose is drawn
as sent, which is every game that never sends one.

PROJECTION AND CAMERA ARE SIXTEEN FLOATS EACH, COLUMN-MAJOR, which is what
uniformMatrix4fv reads with its transpose argument false. WebGL2 rejects a
transpose of true outright, so a row-major matrix here is not a slow path, it
is an error at the call.

DRAWS names a pass and a mesh and carries the instance rows for them. The
layout is a name into what RENDER carried, the same way a mesh's is: one
declaration of a row, and both the side writing the bytes and the side telling
the card how to read them work from it.

GRAB IS WHO OWNS THE MOUSE, AND IT EXISTS BECAUSE THERE WAS NO SUCH THING AS A
CONSUMED CLICK. A click on the canvas both asked for pointer lock and sent an
ACT, so pressing a button in a widget tree grabbed the pointer every single
time. The client cannot decide between the two on its own -- what is under the
pointer is known on the server, a round trip away, and a lock may only be asked
for inside the gesture that is already over by then. So the server says it in
advance, once, when the answer changes: a menu going up is a message, not a
per-click negotiation. One bit and no tree, so the client still does not know
what it is drawing.")
  (:export #:view #:view-projection #:view-camera #:view-eye #:view-drift
           #:view-yaw #:view-pitch #:view-seq #:view-blend #:view-boom #:view-shoulder #:view-rise
           #:steer #:steer-yaw-per-count #:steer-pitch-per-count
           #:steer-pitch-min #:steer-pitch-max #:+steer-key+
           #:draws #:draws-pass #:draws-mesh #:draws-instances
           #:draws-layout #:draws-data #:draws-key #:+view-key+
           #:draws-from #:draws-pick #:draws-patch-at #:draws-patch
           #:instances #:instances-name #:instances-layout #:instances-count
           #:instances-data #:instances-key
           #:grab #:grab-lock
           #:look #:look-dx #:look-dy #:look-buttons #:look-seq))
(in-package #:lisp-graphics/wire/view)

(defun draws-key (pass mesh)
  "The one draw list a client holds for PASS drawing MESH.

DERIVED AND NOT DECLARED, BECAUSE BOTH SIDES NEED IT AND NEITHER MAY INVENT IT.
lisp-graphics/client/render files a draw under this name and replaces what was there, and
lisp-graphics/serve/echo has to name the same thing to know whether a client is already
holding these bytes. Spelled twice it could be spelled two ways, and the two ways
would not disagree loudly: a server key finer than the client's slot suppresses a
frame the client needed and looks like a tick that stopped.

Pass and mesh and nothing else, for the same reason. A game drawing one mesh in
two passes is drawing two things and a client holds two lists; a game re-sending
one pass's rows for one mesh is replacing one."
  (concatenate 'string pass "/" mesh))

(defparameter +view-key+ "view"
  "The one slot a client holds where it is seen from in.

A client holds one projection, one camera and one eye, and a VIEW frame replaces
all three at once. There is no second slot for a second view to land in, so this
is its type and nothing else.")

(defframe view ()
  (projection :f32-blob)
  (camera :f32-blob)
  (eye :f32-blob)
  (drift :f32-blob)
  (yaw :float)
  (pitch :float)
  (seq :int)
  (blend :bool)
  (boom :float)
  (shoulder :float)
  (rise :float))

(defparameter +steer-key+ "steer"
  "The one slot a client holds what a pointer count is worth in.")

(defframe steer ()
  (yaw-per-count :float)
  (pitch-per-count :float)
  (pitch-min :float)
  (pitch-max :float))

(defframe draws ()
  (pass :string)
  (mesh :string)
  (instances :int)
  (layout :string)
  (data :u8-blob)
  (from :string)
  (pick :u16-blob)
  (patch-at :int)
  (patch :f32-blob)
  (textures :vector))

(defun instances-key (name)
  (concatenate 'string "instances/" name))

(defframe instances ()
  (name :string)
  (layout :string)
  (count :int)
  (data :u8-blob))

(defframe grab ()
  (lock :bool))

(defframe look (:from :client)
  (dx :float)
  (dy :float)
  (buttons :int)
  (seq :int))
