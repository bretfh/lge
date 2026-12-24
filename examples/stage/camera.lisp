(defpackage #:stage
  (:use #:cl)
  #-miser
  (:local-nicknames (#:blob #:lisp-graphics/wire/blob)
                    (#:knob #:lisp-graphics/game/knob)
                    (#:game #:lisp-graphics/game/protocol)
                    (#:frame #:lisp-graphics/wire/frame)
                    (#:layout #:lisp-graphics/gl/layout)
                    (#:target #:lisp-graphics/gl/target)
                    (#:pass #:lisp-graphics/gl/pass)
                    (#:geometry #:lisp-graphics/gl/mesh)
                    (#:program #:lisp-graphics/gl/program)
                    (#:picture #:lisp-graphics/gl/texture)
                    (#:mip #:lisp-graphics/gl/mip)
                    (#:keymap #:lisp-graphics/game/keymap)
                    (#:font #:lisp-graphics/gl/font)
                    (#:text #:lisp-graphics/gl/text)
                    (#:shader #:lisp-graphics/gl/shader)
                    (#:skin #:lisp-graphics/gl/skin)
                    (#:pose #:lisp-graphics/wire/pose)
                    (#:view #:lisp-graphics/wire/view)
                    (#:scene #:lisp-graphics/wire/scene)
                    (#:wid #:lisp-graphics/ui/widget)
                    (#:uidraw #:lisp-graphics/ui/draw)
                    (#:ui #:lisp-graphics/ui/screen)
                    (#:m #:lisp-graphics/shared/math)
                    (#:s #:lisp-graphics/shared/scalar)
                    (#:app #:lisp-graphics/app)
                    (#:core #:lisp-graphics/core)
                    (#:render #:lisp-graphics/render))
  (:documentation "Three cubes, a rigged arm, an offscreen target, and no client
code.

This is the smallest game that uses the whole 3D layer, and it is here to prove
the layer rather than to be a game. What it declares is what a real one would:
a vertex layout, an instance layout, a mesh built as octets, a low-resolution
colour target, a world pass that fills it and a fullscreen pass that puts it on
the screen. What it sends is a shaders frame, a render frame, a mesh frame, and
a view and a draw list every tick.

STEP ONE IS THE CUBE AND STEP TWO IS THE TARGET. The world pass draws into
\"offscreen\" at 320 by 180 with depth testing and back-face culling on, and the
present pass draws three vertices out of gl_VertexID -- no buffer bound at all
-- sampling that target through a sampler named for it. If the cube appears and
it is chunky, both steps worked: chunky is the low-resolution target being
magnified, and a cube that is solid rather than turned inside out is the winding
and the culling agreeing.

THE MESH IS BUILT AS OCTETS AND THE LAYOUT IS THE ONLY DESCRIPTION OF THEM. The
row is a position, a normal and a normalised three-byte colour: twenty seven
bytes of content in a stride of twenty eight, because the layout aligns the row
to its widest field and neither this file nor the client writes that number
down. Getting the padding wrong here would draw every face out of the next
one's normal, which is why the padding is derived and not typed.

STEP THREE IS THE ARM AND IT IS THE ONE THING HERE THAT MOVES A VERTEX ON THE
CARD. A three joint rig stands at the origin, a looping clip bends it, and every
tick sends a POSE: sixteen floats a joint, already through the inverse bind, as
a four by three RGBA32F texture the vertex shader reads with texelFetch. The
rings where two bones meet are weighted half and half, so the seam bends rather
than hinging, and the colour is the weighted bone index -- which means the
gradient down the arm IS the weights, drawn. If it ever folds to a point, the
inverse binds are being applied twice or in the wrong order.

THE JOINT ATTRIBUTE IS uvec4 AND NOT ivec4, AND THE DIFFERENCE IS THE WHOLE
DRAW. A joint index is a :U8 field read with vertexAttribIPointer, which makes
it UNSIGNED integer data, and a shader input of signed integer type is not
linkable against unsigned attribute data: every drawElements is INVALID_OPERATION
with the message \"vertex shader input type does not match the type of the bound
vertex attribute\", the draw never happens, and the arm is simply absent. Nothing
in the Lisp is wrong when that happens and nothing in the Lisp can see it -- the
mesh uploads, the pass runs, the palette goes up, and the log says every one of
them was fine. It cost this file an afternoon. Signed joints would want :I8.

THE PALETTE'S PLACEHOLDER IS AN IDENTITY PALETTE AND NOT A BLANK. A pass may
only bind a texture that is declared, so the arm pass would have nothing to name
before the first pose arrived. The declared one is RGBA8 holding the identity
matrix per joint, and an identity palette IS the bind pose -- 255 reads back as
exactly 1.0 through texelFetch -- so the arm stands straight until the first
pose lands instead of collapsing while it waits.

STEP FOUR IS THE LETTERING AND IT IS DRAWN, NOT OVERLAID. Two more passes read
one R8 glyph sheet: a HUD line in the offscreen target's own pixels and a label
standing at a point in the world, billboarded off the camera matrix. Both are
the same instance rows out of LISP-GRAPHICS/GL/TEXT and the same unit quad -- what
differs is the shader that decides where text space IS. Nothing about either is
a DOM element: they are inside the low-resolution target, so they are magnified
by the present pass exactly as the cubes are, and if the letters are crisp then
the whole-texel rectangles and the NEAREST magnification are both doing their
job. A blurry caption is a failure and looks like one.

THE HUD LINE IS BROKEN BY THE ENGINE AND NOT BY WHOEVER TYPED IT. FONT:WRAP is
handed a column in offscreen pixels and answers the lines, and FONT:MEASURE
centres the world label over its cube. ~/git/cl/lge picks widths like :w (px 20)
by eye because a server cannot measure DOM text; this one measured it.

STEP FIVE IS THE KEYBOARD AND THIS GAME DOES NOT KNOW WHICH KEYS IT HAS. It
declares a keymap -- codes paired with actions it named -- and dispatches on the
action, so there is no \"KeyW\" anywhere below this line. Rebinding is a
DEFKEYMAP at the REPL: the registry notifies, the engine resends, and the
browser resolves the new key on the next press with nothing rebuilt and nobody
reconnected. Two maps are declared to make the point that switching is one call.

Turn it while it runs:

  (stage:knob :distance 8.0)     stand further back
  (stage:knob :orbit 0.0)        stop the camera
  (stage:knob :swing 0.0)        straighten the elbow
  (stage:reshade)                after editing a shader mixin
  (stage:fly-by \"esdf\")          the same actions, one row to the left
  (keymap:defkeymap \"wasd\"       or bind them wherever you like
    (\"KeyI\" :closer))")
  #+miser
  (:export #:fly #:look #:view-matrices #:frame-matrices #:button-at #:input #:*clock*)
  #-miser
  (:export #:stage #:reshade
           #:cube-bytes #:rows-bytes #:view-frame #:draws-frame
           #:arm-bytes #:arm-draws-frame #:pose-frame #:rig-frame
           #:identity-palette #:declare-rig #:declare-keys #:fly-by #:fly
           #:hud-text #:hud-draws-frame #:label-draws-frame
           #:menu-tree #:declare-menu #:pressed-at #:*last-press*
           #:lit #:cube #:present #:skinned #:arm #:caption #:hud #:label
           #:panel))
(in-package #:stage)

(defparameter *rate* 30)
(defparameter *wide* 320
  "The offscreen target's width. Small on purpose: a present pass magnifying a
low-resolution target is the one thing in a screenshot that cannot be a
coincidence.")
(defparameter *high* 180)
(defparameter *canvas-wide* 1280)
(defparameter *canvas-high* 720)
(defparameter *distance* 7.8)
(defparameter *eye-height* 3.2)
(defparameter *orbit* 0.55)
(defparameter *half* 0.5)
(defparameter *look-at* 1.2
  "How high up the arm the camera aims. The cubes sit on the floor and the arm
stands two and a half metres out of it, and a camera aimed at the origin puts
the thing that moves along the top edge of the frame.")

(defvar *clock* 0.0)
(defvar *spin* 0.0)
(defparameter *step* 0.25
  "How far one press moves the camera. A press and not a hold: what this example
is showing is that an action arrives, and repeating it under a held key would be
a movement model, which is the game's business and not the engine's.")

(defun fly (action)
  "Move the camera the way ACTION says, or do nothing for an action nobody
declared -- which is what an unbound key resolves to and is not an error."
  (case action
    (:left (decf *spin* *step*))
    (:right (incf *spin* *step*))
    (:closer (setf *distance* (max 2.0 (- *distance* *step*))))
    (:further (setf *distance* (min 24.0 (+ *distance* *step*))))
    (:higher (incf *eye-height* *step*))
    (:lower (decf *eye-height* *step*)))
  action)

(defun look (dx)
  (incf *spin* (* 0.004 dx)))

(defun view-matrices ()
  (let* ((angle (+ (* *clock* *orbit*) *spin*))
         (eye (lisp-graphics/shared/math:v3 (* *distance* (lisp-graphics/shared/scalar:sin* angle))
                                   *eye-height*
                                   (* *distance* (lisp-graphics/shared/scalar:cos* angle))))
         (camera (lisp-graphics/shared/math:m4look-at
                  eye (lisp-graphics/shared/math:v3 0.0 *look-at* 0.0)
                  (lisp-graphics/shared/math:v3 0.0 1.0 0.0)))
         (projection (lisp-graphics/shared/math:m4perspective
                      (lisp-graphics/shared/scalar:deg 52.0)
                      (/ (float *wide* 1.0) (float *high* 1.0))
                      0.1 100.0)))
    (values camera projection eye)))
