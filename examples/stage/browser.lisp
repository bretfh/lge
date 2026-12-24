(in-package #:stage)

(defun hud-draws-frame ()
  (multiple-value-bind (data count layout) (hud-rows)
    (view:draws :pass "hud" :mesh text:+quad-mesh+ :instances count :layout layout :data data)))

(defun label-draws-frame ()
  (multiple-value-bind (data count layout) (label-rows)
    (view:draws :pass "label" :mesh text:+quad-mesh+ :instances count :layout layout :data data)))

(defun view-frame ()
  "Where the frame is seen from: a perspective projection matching the offscreen
target's shape, and a camera orbiting the origin.

The aspect is the TARGET's and not the canvas's. The world pass draws into a 320
by 180 framebuffer, and a projection built from the canvas would stretch
everything by whatever the window happened to be."
  (multiple-value-bind (camera projection eye) (view-matrices)
    (view:view :projection projection :camera camera :eye eye)))

(defun rig-frame ()
  "The arm's skeleton, as the client will be told about it. It has to reach a
client before any pose naming it, the way a layout precedes a mesh: a pose
naming a skeleton the client holds nothing about is refused, and a refused pose
is a rig in its bind pose rather than an error."
  (skin:skeleton-frame (skin:skeleton-named "arm")))

(defun pose-frame ()
  "The arm's palette at the current clock, as a pose frame.

The clip is sampled here and never in the browser. What crosses is sixteen
floats a joint already multiplied through the inverse bind; the client holds no
keyframes and does not know what a clip is, exactly as it holds no shader
source."
  (let ((clip (skin:clip-named "wave")))
    (unless *palette*
      (setf *palette* (skin:palette-buffer clip)))
    (skin:frame clip *clock* *palette*)))

(defun arm-draws-frame ()
  "The arm, drawn once, with no instance rows at all.

A draw with no instances is a plain drawElements, which is what one of a thing
is. It goes out once when a client arrives and never again: what moves is the
palette, and re-sending an unchanged draw list every tick is exactly the cost the
wire was shaped to avoid.

THAT SENTENCE WAS FALSE FOR AS LONG AS IT HAD BEEN WRITTEN. The tick broadcast
this every tick beside everything else, and the docstring said otherwise because
nothing counted. src/serve/meter.lisp counted, and now the key this frame goes out
under is what makes the sentence true rather than intended."
  (view:draws :pass "arm" :mesh "arm"))

(defun draws-frame ()
  (view:draws :pass "world" :mesh "cube" :instances (length +rows+)
              :layout "cube-rows" :data (rows-bytes)))

(defun frames ()
  "Everything this game draws, each under the key that names it on the client.

ONE LIST FOR THE GREETING AND FOR THE TICK. A client that has just arrived and a
client that has been here a minute are then holding the same frames under the same
keys, so the tick immediately after a greeting finds nothing changed and sends
nothing, which is the send a new client used to pay for twice.

THE KEY IS THE SLOT THE FRAME LANDS IN AND NOT A NAME MADE UP HERE.
VIEW:DRAWS-KEY is what lisp-graphics/client/render files a draw list under and
POSE:PALETTE-TEXTURE is what a palette goes up as; both are in the wire because
both images need them. The view is keyed by its own type, because a client holds
one projection and one camera and there is no second slot for it to land in.

THE FOUR DRAWS FRAMES DIFFER BY PASS AND THAT IS THE WHOLE OF WHY THIS IS A LIST
OF KEYS RATHER THAN A LIST OF FRAMES. The label and the HUD draw the same quad
mesh, and keyed by mesh or by type they would cancel each other: one of them would
be sent, the other seen as a repeat of it, and the picture would lose a pass in a
way that looks exactly like a tick that stopped."
  (list (cons (view:draws-key "world" "cube") (draws-frame))
        (cons (view:draws-key "arm" "arm") (arm-draws-frame))
        (cons (view:draws-key "label" text:+quad-mesh+) (label-draws-frame))
        (cons (view:draws-key "hud" text:+quad-mesh+) (hud-draws-frame))
        (cons "view" (view-frame))
        (cons (pose:palette-texture "arm") (pose-frame))))

(defmethod game:greet ((g stage) id)
  "The engine's declarations, then this game's first frame of state.

CALL-NEXT-METHOD sends programs, textures, the graph and the meshes in the order
the client can take them, which is the engine's to know and used to be eighteen
lines here. What is left is what only this game knows: its rig, its pose, where
it is seen from and what it is drawing.

SKELETON BEFORE POSE, and that one is still ours: a pose whose skeleton the
client has not heard of is refused outright, because a palette on its own is a
run of floats whose length is the only clue to its shape.

THE RIG IS SENT UNKEYED AND EVERYTHING AFTER IT IS KEYED. A skeleton frame is
declaration and goes once to each client by construction; the rest is state, and
saying so here is what lets the tick behind it stop repeating itself.

AND THE MOUSE BELONGS TO THE MENU. CALL-NEXT-METHOD has just sent a screen with
buttons on it, so this page must not grab the pointer the moment somebody
presses one. It costs this example its mouse-look, which is the honest trade: a
game with a menu that comes and goes sends GRAB both ways as it does. The keys
are untouched by it: a keymap is resolved on the page and never asked the
pointer's permission, so flying with WASD works whether the menu is up or not."
  (call-next-method)
  (lisp-graphics/serve/socket:send-to id (view:grab :lock nil))
  (lisp-graphics/serve/socket:send-to id (rig-frame))
  (dolist (pair (frames))
    (lisp-graphics/serve/socket:send-to id (cdr pair) :key (car pair))))

(defmethod game:act ((g stage) id what)
  "A look turns the camera, a press is offered to the menu, and a key does
whatever it was bound to.

THE TWO KINDS OF ACT ARE TOLD APART BY NAME AND NOT BY ARITY. A press arrives as
the name \"pointer\" and two numbers; a key arrives as its code and the action the
page resolved it to. Both are ACT frames because both are a thing the player did,
and a game that wanted a third kind would add a third arm here rather than a verb
to the engine.

The hit test is here and not in the browser, which is why a press arrives as two
numbers and nothing else. What it costs is a round trip before the button's
caption changes; what it buys is a client that still does not know what a widget
is.

KEYMAP:ACTION AND NOT SCENE:ACT-NAME. What arrives is a code and the action the
client resolved it to, and this game reads only the second: it is why there is
no key code in this file outside DECLARE-KEYS, and why rebinding it costs a form
at a REPL rather than an edit here and a client build."
  (declare (ignore id))
  (let ((type (frame:frame-type what)))
    (cond ((string= "look" type)
           (look (view:look-dx what)))
          ((not (string= "act" type)) nil)
          ((not (lisp-graphics/wire/scene:act-down what)) nil)
          ((string= "pointer" (lisp-graphics/wire/scene:act-name what))
           (multiple-value-bind (on arg which)
               (pressed-at (lisp-graphics/wire/scene:act-x what) (lisp-graphics/wire/scene:act-y what))
             (setf *last-press* (list on arg which))
             (when (equal "menu" on) (%turn arg))))
          (t (fly (keymap:action (lisp-graphics/wire/scene:act-action what)))))))

(defmethod game:tick :after ((g stage) seconds)
  (declare (ignore seconds))
  (unless (typep (core:context g) 'app:context)
    (dolist (pair (frames)) (lisp-graphics/serve/socket:broadcast (cdr pair) :key (car pair)))))
