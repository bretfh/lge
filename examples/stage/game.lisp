(defpackage #:stage
  (:use #:cl)
  (:local-nicknames (#:blob #:lge2/wire/blob)
                    (#:knob #:lge2/game/knob)
                    (#:game #:lge2/game/protocol)
                    (#:frame #:lge2/wire/frame)
                    (#:layout #:lge2/gl/layout)
                    (#:target #:lge2/gl/target)
                    (#:pass #:lge2/gl/pass)
                    (#:geometry #:lge2/gl/mesh)
                    (#:program #:lge2/gl/program)
                    (#:picture #:lge2/gl/texture)
                    (#:mip #:lge2/gl/mip)
                    (#:keymap #:lge2/game/keymap)
                    (#:font #:lge2/gl/font)
                    (#:text #:lge2/gl/text)
                    (#:shader #:lge2/gl/shader)
                    (#:skin #:lge2/gl/skin)
                    (#:pose #:lge2/wire/pose)
                    (#:view #:lge2/wire/view)
                    (#:scene #:lge2/wire/scene)
                    (#:wid #:lge2/ui/widget)
                    (#:uidraw #:lge2/ui/draw)
                    (#:ui #:lge2/ui/screen)
                    (#:m #:lge2/shared/math)
                    (#:s #:lge2/shared/scalar)
                    (#:actors #:lge2/run/actors)
                    (#:sock #:lge2/serve/socket))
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
the same instance rows out of LGE2/GL/TEXT and the same unit quad -- what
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

(defparameter *bone* 0.9
  "How long one bone of the arm is, which is also how far apart its joints stand
in the bind pose and how tall one segment of the mesh is. One number, because a
mesh whose rings did not sit exactly on the joints would shear at every seam.")

(defparameter *swing* 0.9
  "How far the elbow turns each way, in radians.")

(defparameter *curl* 1.1
  "How far the wrist turns each way, in radians. Two joints bending the same way
is a bow and reads as one hinge; two out of phase is unmistakably two.

THE WRIST IS A QUARTER PERIOD BEHIND THE ELBOW, and that is about screenshots
rather than about animation. Given the same phase, both joints pass through zero
at the same instant twice a cycle, and a picture taken at a moment nobody chose
lands on a perfectly straight column often enough to be believed -- which looks
exactly like a rig whose palette is stuck at the identity. Out of phase, there is
no moment at which the arm is straight. %XTURN says why they also bend about
different axes.")

(defvar *clock* 0.0)
(defvar *spin* 0.0)
(defvar *palette* nil
  "The buffer PALETTE fills every tick. Allocated once and handed back forever,
because SKIN:PALETTE conses nothing when it is given one and that is the whole
argument of the file it lives in.")

(knob:defknob :distance *distance*)
(knob:defknob :eye-height *eye-height*)
(knob:defknob :orbit *orbit*)
(knob:defknob :half *half*)
(knob:defknob :look-at *look-at*)
(knob:defknob :swing *swing* :after (lambda () (declare-rig)))
(knob:defknob :curl *curl* :after (lambda () (declare-rig)))

(shader:define-shader-entity lit () ())

(shader:define-class-shader (lit :fragment 10)
  "vec3 lit(vec3 colour, vec3 normal) {"
  "  vec3 n = normalize(normal);"
  "  vec3 sun = normalize(vec3(0.40, 0.85, 0.35));"
  "  vec3 fill = normalize(vec3(-0.65, 0.20, -0.70));"
  "  float key = max(dot(n, sun), 0.0);"
  "  float bounce = max(dot(n, fill), 0.0);"
  "  return colour * (0.22 + 0.70 * key + 0.34 * bounce);"
  "}")

(shader:define-shader-entity cube (lit) ())

(shader:define-class-shader (cube :vertex)
  "layout(location = 0) in vec3 a_pos;"
  "layout(location = 1) in vec3 a_normal;"
  "layout(location = 2) in vec2 a_uv;"
  "layout(location = 3) in float a_layer;"
  "layout(location = 4) in vec3 a_colour;"
  "layout(location = 5) in vec3 i_offset;"
  "layout(location = 6) in vec3 i_tint;"
  "layout(location = 7) in float i_layer;"
  "uniform mat4 u_projection;"
  "uniform mat4 u_camera;"
  "out vec3 v_normal;"
  "out vec3 v_colour;"
  "out vec2 v_uv;"
  "flat out int v_layer;"
  "void main() {"
  "  v_normal = a_normal;"
  "  v_colour = a_colour * i_tint;"
  "  v_uv = a_uv;"
  "  v_layer = int(a_layer + i_layer + 0.5);"
  "  gl_Position = u_projection * u_camera * vec4(a_pos + i_offset, 1.0);"
  "}")

(shader:define-class-shader (cube :fragment 100)
  "uniform sampler2DArray u_tiles;"
  "in vec3 v_normal;"
  "in vec3 v_colour;"
  "in vec2 v_uv;"
  "flat in int v_layer;"
  "out vec4 frag;"
  "void main() {"
  "  vec3 tile = texture(u_tiles, vec3(v_uv, float(v_layer))).rgb;"
  "  frag = vec4(lit(tile * v_colour, v_normal), 1.0);"
  "}")

(shader:define-shader-entity present () ())

(shader:define-class-shader (present :vertex)
  "out vec2 v_uv;"
  "void main() {"
  "  vec2 corner = vec2(float((gl_VertexID << 1) & 2), float(gl_VertexID & 2));"
  "  v_uv = corner;"
  "  gl_Position = vec4(corner * 2.0 - 1.0, 0.0, 1.0);"
  "}")

(shader:define-class-shader (present :fragment)
  "uniform sampler2D u_offscreen;"
  "in vec2 v_uv;"
  "out vec4 frag;"
  "void main() {"
  "  vec3 colour = texture(u_offscreen, v_uv).rgb;"
  "  vec2 off = v_uv - 0.5;"
  "  float edge = 1.0 - 1.25 * dot(off, off);"
  "  colour += vec3(0.05, 0.06, 0.10) * (1.0 - v_uv.y);"
  "  frag = vec4(colour * edge, 1.0);"
  "}")

(shader:define-shader-entity skinned () ())

(shader:define-class-shader (skinned :vertex 10)
  "uniform highp sampler2D u_palette;"
  "mat4 bone(int j) {"
  "  return mat4(texelFetch(u_palette, ivec2(0, j), 0),"
  "              texelFetch(u_palette, ivec2(1, j), 0),"
  "              texelFetch(u_palette, ivec2(2, j), 0),"
  "              texelFetch(u_palette, ivec2(3, j), 0));"
  "}"
  "mat4 skin(uvec4 joints, vec4 weights) {"
  "  return bone(int(joints.x)) * weights.x + bone(int(joints.y)) * weights.y"
  "       + bone(int(joints.z)) * weights.z + bone(int(joints.w)) * weights.w;"
  "}")

(shader:define-shader-entity arm (lit skinned) ())

(shader:define-class-shader (arm :vertex 100)
  "layout(location = 0) in vec3 a_pos;"
  "layout(location = 1) in vec3 a_normal;"
  "layout(location = 2) in uvec4 a_joints;"
  "layout(location = 3) in vec4 a_weights;"
  "uniform mat4 u_projection;"
  "uniform mat4 u_camera;"
  "out vec3 v_normal;"
  "out float v_bone;"
  "void main() {"
  "  mat4 m = skin(a_joints, a_weights);"
  "  v_normal = mat3(m) * a_normal;"
  "  v_bone = dot(vec4(a_joints), a_weights);"
  "  gl_Position = u_projection * u_camera * (m * vec4(a_pos, 1.0));"
  "}")

(shader:define-class-shader (arm :fragment 100)
  "in vec3 v_normal;"
  "in float v_bone;"
  "out vec4 frag;"
  "vec3 tone(float b) {"
  "  vec3 hip = vec3(0.97, 0.45, 0.30);"
  "  vec3 elbow = vec3(0.38, 0.86, 0.55);"
  "  vec3 wrist = vec3(0.45, 0.58, 0.99);"
  "  return b < 1.0 ? mix(hip, elbow, b) : mix(elbow, wrist, b - 1.0);"
  "}"
  "void main() {"
  "  frag = vec4(lit(tone(clamp(v_bone, 0.0, 2.0)), v_normal), 1.0);"
  "}")


(shader:define-shader-entity caption () ())

(shader:define-class-shader (caption :fragment 100)
  "uniform sampler2D u_font;"
  "in vec2 v_uv;"
  "in vec4 v_tint;"
  "out vec4 frag;"
  "void main() {"
  "  float ink = texture(u_font, v_uv).r;"
  "  if (ink < 0.35) discard;"
  "  frag = vec4(v_tint.rgb, v_tint.a * ink);"
  "}")

(shader:define-shader-entity hud (caption) ())

(shader:define-class-shader (hud :vertex 100)
  "layout(location = 0) in vec2 a_corner;"
  "layout(location = 1) in vec4 i_rect;"
  "layout(location = 2) in vec4 i_uv;"
  "layout(location = 3) in vec4 i_tint;"
  "uniform vec2 u_resolution;"
  "out vec2 v_uv;"
  "out vec4 v_tint;"
  "void main() {"
  "  vec2 p = i_rect.xy + a_corner * i_rect.zw;"
  "  v_uv = mix(i_uv.xy, i_uv.zw, a_corner);"
  "  v_tint = i_tint;"
  "  vec2 ndc = (p / u_resolution) * vec2(2.0, -2.0) + vec2(-1.0, 1.0);"
  "  gl_Position = vec4(ndc, 0.0, 1.0);"
  "}")

(shader:define-shader-entity label (caption) ())

(shader:define-class-shader (label :vertex 100)
  "layout(location = 0) in vec2 a_corner;"
  "layout(location = 1) in vec4 i_rect;"
  "layout(location = 2) in vec4 i_uv;"
  "layout(location = 3) in vec4 i_tint;"
  "uniform mat4 u_projection;"
  "uniform mat4 u_camera;"
  "out vec2 v_uv;"
  "out vec4 v_tint;"
  "void main() {"
  "  vec2 p = i_rect.xy + a_corner * i_rect.zw;"
  "  vec3 right = vec3(u_camera[0][0], u_camera[1][0], u_camera[2][0]);"
  "  vec3 up = vec3(u_camera[0][1], u_camera[1][1], u_camera[2][1]);"
  "  vec3 at = vec3(1.90, 1.35, 0.00) + right * p.x - up * p.y;"
  "  v_uv = mix(i_uv.xy, i_uv.zw, a_corner);"
  "  v_tint = i_tint;"
  "  gl_Position = u_projection * u_camera * vec4(at, 1.0);"
  "}")

(shader:define-shader-entity panel () ())

(shader:define-class-shader (panel :vertex 100)
  "layout(location = 0) in vec2 a_corner;"
  "layout(location = 1) in vec4 i_rect;"
  "layout(location = 2) in vec4 i_tint;"
  "uniform vec2 u_resolution;"
  "out vec4 v_tint;"
  "void main() {"
  "  vec2 p = i_rect.xy + a_corner * i_rect.zw;"
  "  v_tint = i_tint;"
  "  vec2 ndc = (p / u_resolution) * vec2(2.0, -2.0) + vec2(-1.0, 1.0);"
  "  gl_Position = vec4(ndc, 0.0, 1.0);"
  "}")

(shader:define-class-shader (panel :fragment 100)
  "in vec4 v_tint;"
  "out vec4 frag;"
  "void main() {"
  "  frag = v_tint;"
  "}")

(defparameter +faces+
  '(((1.0 0.0 0.0) (0.0 0.0 -1.0) (0.0 1.0 0.0) (232 226 220) 9)
    ((-1.0 0.0 0.0) (0.0 0.0 1.0) (0.0 1.0 0.0) (232 226 220) 9)
    ((0.0 1.0 0.0) (1.0 0.0 0.0) (0.0 0.0 -1.0) (255 255 255) 3)
    ((0.0 -1.0 0.0) (1.0 0.0 0.0) (0.0 0.0 1.0) (200 200 205) 2)
    ((0.0 0.0 1.0) (1.0 0.0 0.0) (0.0 1.0 0.0) (232 226 220) 9)
    ((0.0 0.0 -1.0) (-1.0 0.0 0.0) (0.0 1.0 0.0) (232 226 220) 9))
  "Each face as its outward normal, the direction that is right when you look at
it from outside, the direction that is up, its colour, and the atlas layer it
takes its texture from.

The sides take one layer and the top and bottom take others, so a cube reads as
a made thing rather than as a shape wrapped in one picture. The tint stays,
multiplied into the sample: a texture and a colour are different questions and
the shader answers both.

RIGHT CROSS UP IS THE NORMAL for every row, and that is what makes the four
corners come out counter-clockwise seen from outside. Get one row's right and up
the other way round and that face alone is culled: a cube with a hole in it,
which reads as a broken mesh rather than as a sign flip.")

(defparameter +corners+
  '((-1.0 -1.0) (1.0 -1.0) (1.0 1.0) (-1.0 1.0))
  "Bottom left, bottom right, top right, top left, in the plane of the face.")

(defparameter +winding+ '(0 1 2 0 2 3))

(defun %f32 (out x)
  "One single-precision float onto OUT, little-endian, four octets."
  (let ((bits (blob:single-bits (float x 1.0))))
    (dotimes (i 4)
      (vector-push-extend (ldb (byte 8 (* i 8)) bits) out))))

(defun %axis (normal right up sr su i)
  (+ (* (nth i normal) *half*)
     (* (nth i right) *half* sr)
     (* (nth i up) *half* su)))

(defun cube-bytes ()
  "The cube as a vertex blob and an index blob: twenty four vertices of twenty
eight bytes, and thirty six indices.

Four vertices a face and not eight for the whole cube, because a corner of a
cube has three different normals and a vertex has one. Sharing them would smooth
a shape whose whole character is that it is not smooth."
  (let ((verts (make-array 0 :element-type '(unsigned-byte 8)
                             :adjustable t :fill-pointer 0))
        (indices (make-array 0 :element-type '(unsigned-byte 32)
                               :adjustable t :fill-pointer 0))
        (base 0))
    (dolist (face +faces+)
      (destructuring-bind (normal right up colour layer) face
        (dolist (corner +corners+)
          (dotimes (i 3)
            (%f32 verts (%axis normal right up (first corner) (second corner) i)))
          (dotimes (i 3) (%f32 verts (nth i normal)))
          (%f32 verts (* 0.5 (+ 1.0 (first corner))))
          (%f32 verts (* 0.5 (+ 1.0 (second corner))))
          (%f32 verts (float layer 1.0))
          (dolist (c colour) (vector-push-extend c verts))
          (vector-push-extend 0 verts))
        (dolist (k +winding+) (vector-push-extend (+ base k) indices))
        (setf base (+ base 4))))
    (values (coerce verts '(simple-array (unsigned-byte 8) (*)))
            (coerce indices '(simple-array (unsigned-byte 32) (*))))))

(defparameter +rows+
  '((1.90 0.00 1.00 0.92 0.88 0.0)
    (-0.95 -1.65 0.92 1.00 0.94 8.0)
    (-0.95 1.65 0.90 0.94 1.00 4.0))
  "One cube an entry: where it stands on x and on z, the colour its faces are
multiplied by, and how far its atlas layers are shifted along.

The layer offset is per instance, so three cubes sharing one mesh and one
texture are still three different materials. It is bounded by what the sheet
holds: the tileset's last row is empty, and an offset that walks a face into it
draws a black cube rather than failing, because sampling a layer that exists and
is blank is not an error anywhere. That is the instance row doing what
it is for: the thing that differs travels with the instance and the thing that
does not stays in the vertex buffer.

A TRIANGLE AND NOT A ROW. The camera orbits, so three cubes in a line spend a
third of every turn edge-on to it and overlap into one shape. Three points a
third of a turn apart are separated from every angle, which is what a picture
taken at a moment nobody chose has to be.")

(defun rows-bytes ()
  "The instance rows: an offset and a tint, six floats and twenty four bytes
each.

They are rebuilt every tick because the offsets bob, which is the point: an
instance row is the thing that changes and a vertex buffer is the thing that
does not."
  (let ((out (make-array 0 :element-type '(unsigned-byte 8)
                           :adjustable t :fill-pointer 0)))
    (dolist (row +rows+ (coerce out '(simple-array (unsigned-byte 8) (*))))
      (let ((bob (* 0.22 (s:sin* (+ (* 1.4 *clock*) (first row))))))
        (%f32 out (first row))
        (%f32 out bob)
        (%f32 out (second row))
        (%f32 out (third row))
        (%f32 out (fourth row))
        (%f32 out (fifth row))
        (%f32 out (sixth row))))))

(defparameter +rig-rings+
  '((0 0.34 (0 0 0 0) (255 0 0 0))
    (1 0.30 (0 1 0 0) (128 127 0 0))
    (2 0.26 (1 2 0 0) (128 127 0 0))
    (3 0.22 (2 0 0 0) (255 0 0 0)))
  "The arm as four rings stacked up the Y axis: which joint the ring sits on,
how wide it is, the four joints its corners are bound to, and the four weights.

THE RINGS AT THE JOINTS ARE HALF AND HALF, AND THAT IS THE WHOLE DEMONSTRATION.
A ring bound entirely to one bone hinges: the segment above it swings and the
segment below it does not, and the two pull apart at the seam. Weighted half to
each, the ring lands on the average of the two bones' matrices and the surface
bends through the joint instead of breaking at it. 128 and 127 and not 128 and
128, because a weight is a normalised octet and the four have to come to 255 or
the vertex is scaled by however much they miss it by.

The taper is not decoration. A column of constant width has no up and no down in
a still picture, so a rig that had quietly been posed upside down would look
exactly like one that had not.")

(defparameter +side-normals+
  '((0.0 0.0 -1.0) (1.0 0.0 0.0) (0.0 0.0 1.0) (-1.0 0.0 0.0))
  "The outward normal of the face between corner C of a ring and corner C+1,
in the order +CORNERS+ names them.")

(defun %zturn (radians)
  "A turn of RADIANS about Z as a quaternion, (x y z w)."
  (list 0.0 0.0 (s:sin* (* 0.5 radians)) (s:cos* (* 0.5 radians))))

(defun %xturn (radians)
  "A turn of RADIANS about X as a quaternion, (x y z w).

THE TWO JOINTS BEND ABOUT DIFFERENT AXES, and that is about screenshots rather
than about animation. The camera orbits the Y axis, so a bend about Z is side-on
from two quarters of every turn and edge-on from the other two: a picture taken
at a moment nobody chose lands on the edge-on view half the time, and an arm bent
straight towards the lens looks exactly like an arm that is not bent. Bending the
wrist about X puts the two joints a quarter turn apart, so from every angle at
least one of them is side-on."
  (list (s:sin* (* 0.5 radians)) 0.0 0.0 (s:cos* (* 0.5 radians))))

(defun %shift (dy)
  "The matrix that moves a point DY along Y, column-major, sixteen numbers."
  (vector 1.0 0.0 0.0 0.0
          0.0 1.0 0.0 0.0
          0.0 0.0 1.0 0.0
          0.0 dy  0.0 1.0))

(defun declare-rig ()
  "The skeleton and the clip that bends it.

THE INVERSE BIND IS THE INVERSE OF WHERE THE JOINT STANDS AND NOTHING ELSE.
Joint one stands at *BONE* up the Y axis in the bind pose, so its inverse bind
moves a point *BONE* DOWN: that is what takes a vertex of the mesh out of the
pose it was modelled in and into the joint's own frame, ready to be put back by
wherever the joint has moved to. Get it the right way up and a rig at rest is
the identity, joint by joint, and the arm stands exactly where the mesh was
written. Get it wrong and the whole thing folds into the origin, which is the
one failure that looks like a bug in the shader and is not.

EVERY JOINT WITH A PARENT NEEDS A TRANSLATION TRACK EVEN THOUGH IT NEVER MOVES.
A channel a clip leaves out is not a channel of zeroes -- it is the identity --
and the identity translation puts a joint exactly on top of its parent. The
offset from the parent lives in the clip because that is where a joint's local
transform lives; the bind pose is only what the inverse binds undo."
  (skin:defskeleton "arm"
    :joints (vector "hip" "elbow" "wrist")
    :parents (vector -1 0 1)
    :inverses (vector (%shift 0.0)
                      (%shift (- *bone*))
                      (%shift (* -2.0 *bone*))))
  (skin:defclip "wave"
    :skeleton "arm"
    :duration 2.0
    :loop t
    :joints (list (list 1
                        :translate (list (list 0.0 0.0 *bone* 0.0))
                        :rotate (list (list* 0.0 (%zturn (- *swing*)))
                                      (list* 1.0 (%zturn *swing*))
                                      (list* 2.0 (%zturn (- *swing*)))))
                  (list 2
                        :translate (list (list 0.0 0.0 *bone* 0.0))
                        :rotate (list (list* 0.0 (%xturn 0.0))
                                      (list* 0.5 (%xturn *curl*))
                                      (list* 1.0 (%xturn 0.0))
                                      (list* 1.5 (%xturn (- *curl*)))
                                      (list* 2.0 (%xturn 0.0)))))))

(defun identity-palette (joints)
  "A palette of JOINTS identity matrices as RGBA8 octets: three texels a joint,
one row of the matrix each, the shape LGE2/WIRE/POSE derives.

AN IDENTITY MATRIX HOLDS NOTHING BUT ZERO AND ONE, which is why the placeholder
can be eight bit at all. texelFetch on an RGBA8 texture answers the octet over
255, so 255 comes back as exactly 1.0 and 0 as exactly 0.0, and the shader
cannot tell this apart from the RGBA32F palette that replaces it. Element (row
R, column C) is at (+ (* C 4) R), so the one in each texel sits in the channel
whose index is the texel's own."
  (let ((columns pose:+palette-columns+))
    (let ((out (make-array (* joints columns 4) :element-type '(unsigned-byte 8)
                                                :initial-element 0)))
      (dotimes (j joints out)
        (dotimes (c columns)
          (setf (aref out (+ (* j columns 4) (* c 4) c)) 255))))))

(defun declare-palette ()
  "The arm's palette as a declared texture, so that a pass may name it at all.

A pass binding a texture that is not declared does not register, and the palette
is the one texture this game never builds: it is uploaded by the browser out of
a pose frame. What is declared here is its shape and its name and an identity
matrix per joint, which is the bind pose, so the arm is standing correctly from
the first frame the graph is bound rather than from the first pose that lands.
NEAREST both ways and one level, because a palette is fetched by texel index and
a filtered bone matrix is not a bone matrix."
  (let* ((rig (or (skin:skeleton-named "arm")
                  (error "declare-palette needs the arm skeleton, which ~
                          declare-rig declares. A palette placeholder is one ~
                          row a joint and there is nothing to count")))
         (joints (skin:joint-count rig)))
    (picture:deftexture (pose:palette-texture "arm")
      :kind :2d :width pose:+palette-columns+ :height joints :layers 1
      :levels (list (identity-palette joints))
      :min-filter :nearest :mag-filter :nearest
      :wrap-s :clamp-to-edge :wrap-t :clamp-to-edge)
    joints))

(defun %ring-corner (ring corner)
  (let ((half (second ring))
        (xz (nth corner +corners+)))
    (list (* half (first xz)) (* *bone* (first ring)) (* half (second xz)))))

(defun %rig-vertex (out point normal ring)
  (dolist (c point) (%f32 out c))
  (dolist (c normal) (%f32 out c))
  (dolist (j (third ring)) (vector-push-extend j out))
  (dolist (w (fourth ring)) (vector-push-extend w out)))

(defun arm-bytes ()
  "The arm as a vertex blob and an index blob: fourteen quads of four vertices
of thirty two bytes, and eighty four indices.

Four vertices a quad and none shared, for the cube's reason: a corner of a box
has more than one normal and a vertex has one. The joints and the weights come
off the ring, so every vertex of a ring is bound the same way however many faces
it was copied into -- which is what keeps the seam continuous after it bends.

CCW SEEN FROM OUTSIDE, and the order that gives it is bottom corner, top corner,
top next, bottom next: the first edge runs up and the second runs round, and
up crossed with round is the outward normal. The other way round culls every
side face and draws an arm you can see the inside of."
  (let ((verts (make-array 0 :element-type '(unsigned-byte 8)
                             :adjustable t :fill-pointer 0))
        (indices (make-array 0 :element-type '(unsigned-byte 32)
                               :adjustable t :fill-pointer 0))
        (base 0))
    (flet ((quad (normal corners)
             (dolist (pair corners)
               (%rig-vertex verts (%ring-corner (first pair) (second pair))
                            normal (first pair)))
             (dolist (k +winding+) (vector-push-extend (+ base k) indices))
             (incf base 4)))
      (dotimes (s (1- (length +rig-rings+)))
        (let ((low (nth s +rig-rings+))
              (high (nth (1+ s) +rig-rings+)))
          (dotimes (c 4)
            (let ((d (mod (1+ c) 4)))
              (quad (nth c +side-normals+)
                    (list (list low c) (list high c)
                          (list high d) (list low d)))))))
      (quad '(0.0 -1.0 0.0)
            (loop :for c :below 4 :collect (list (first +rig-rings+) c)))
      (quad '(0.0 1.0 0.0)
            (loop :for c :from 3 :downto 0
                  :collect (list (car (last +rig-rings+)) c))))
    (values (coerce verts '(simple-array (unsigned-byte 8) (*)))
            (coerce indices '(simple-array (unsigned-byte 32) (*))))))

(defun declare-programs ()
  (shader:entity-program 'cube
                         :uniforms (list "u_projection" "u_camera" "u_tiles"))
  (shader:entity-program 'arm
                         :uniforms (list "u_projection" "u_camera" "u_palette"))
  (shader:entity-program 'present :uniforms (list "u_offscreen"))
  (shader:entity-program 'panel :uniforms (list "u_resolution"))
  (shader:entity-program 'hud :uniforms (list "u_resolution" "u_font"))
  (shader:entity-program 'label
                         :uniforms (list "u_projection" "u_camera" "u_font")))

(defun declare-graph ()
  "The layouts, the target and the passes.

The vertex row is twelve bytes of position, twelve of normal and three of
normalised colour, and the layout makes that a stride of twenty eight. The
instance row is six floats. Nothing here says twenty eight and nothing on the
client says it either: the number is derived once and travels.

THE ARM'S JOINTS ARE :INTEGER AND ITS WEIGHTS ARE :NORMALISE, and the two flags
are not interchangeable. A joint index read through vertexAttribPointer is
converted to a float on the way in and arrives in an ivec4 as whatever that
became, so the vertex binds to the wrong bone with nothing illegal having
happened anywhere. A weight is the opposite case: it is an octet standing for a
fraction, and read as an integer it is 255 rather than 1.0 and the vertex flies
off two hundred and fifty five times as far as it should."
  (declare-palette)
  (uidraw:declare-ui)
  (layout:deflayout "cube"
    (pos 3 :f32)
    (normal 3 :f32)
    (uv 2 :f32)
    (layer 1 :f32)
    (colour 3 :u8 :normalise t))
  (layout:deflayout "cube-rows"
    (offset 3 :f32)
    (tint 3 :f32)
    (layer 1 :f32))
  (layout:deflayout "arm"
    (pos 3 :f32)
    (normal 3 :f32)
    (joints 4 :u8 :integer t)
    (weights 4 :u8 :normalise t))
  (target:deftarget "screen"
    :width *canvas-wide* :height *canvas-high*)
  (target:deftarget "offscreen"
    :width *wide* :height *high* :colour :rgba8 :depth t)
  (pass:defpass "world"
    :program "cube" :target "offscreen" :priority 10 :kind :draws
    :clear (list 0.07 0.08 0.13 1.0) :clear-mask (list :colour :depth)
    :depth-test t :depth-func :lequal :depth-write t
    :cull :back :winding :ccw :blend nil
    :textures (list (cons "tiles" "u_tiles")))
  (pass:defpass "arm"
    :program "arm" :target "offscreen" :priority 15 :kind :draws
    :depth-test t :depth-func :lequal :depth-write t
    :cull :back :winding :ccw :blend nil
    :textures (list (cons (pose:palette-texture "arm") "u_palette")))
  (pass:defpass "label"
    :program "label" :target "offscreen" :priority 16 :kind :draws
    :depth-test t :depth-func :lequal :depth-write nil
    :cull nil :blend :alpha
    :textures (list (cons font:+built-in-texture+ "u_font")))
  (pass:defpass "hud"
    :program "hud" :target "offscreen" :priority 18 :kind :draws
    :depth-test nil :depth-write nil :cull nil :blend :alpha
    :textures (list (cons font:+built-in-texture+ "u_font")))
  (pass:defpass "ui-panel"
    :program "panel" :target "offscreen" :priority 17 :kind :draws
    :depth-test nil :depth-write nil :cull nil :blend :alpha)
  (pass:defpass "ui-text"
    :program "hud" :target "offscreen" :priority 19 :kind :draws
    :depth-test nil :depth-write nil :cull nil :blend :alpha
    :textures (list (cons font:+built-in-texture+ "u_font")))
  (pass:defpass "present"
    :program "present" :target "screen" :priority 20 :kind :fullscreen
    :clear (list 0.0 0.0 0.0 1.0) :clear-mask (list :colour)
    :depth-test nil :depth-write nil :cull nil :blend nil))

(defparameter +tile+ 64)

(defun declare-texture ()
  "The tileset beside this file, cut into layers and given a mip chain.

A 512 by 256 sheet of 64 pixel tiles becomes a 64 by 64 array texture of thirty
two layers, because an atlas laid out as a grid and an atlas laid out as layers
are the same bytes in a different order and only one of them can be sampled
without bleeding. A grid needs a half-texel inset at every tile edge and still
bleeds once it is minified; layers have edges the hardware already knows about.

The chain is built here rather than by the driver. GENERATEMIPMAP box-filters
alpha along with everything else, so a cut surface averages its holes away and a
railing turns solid at distance."
  (multiple-value-bind (sheet width height)
      (picture:png-octets (merge-pathnames "tileset.png"
                                           (asdf:system-source-directory :stage)))
    (let* ((across (floor width +tile+))
           (down (floor height +tile+))
           (layers (* across down))
           (base (make-array (* layers +tile+ +tile+ 4)
                             :element-type '(unsigned-byte 8))))
      (dotimes (layer layers)
        (let ((tx (* +tile+ (mod layer across)))
              (ty (* +tile+ (floor layer across))))
          (dotimes (row +tile+)
            (let ((from (* 4 (+ (* width (+ ty row)) tx)))
                  (into (* 4 (+ (* layer +tile+ +tile+) (* row +tile+)))))
              (replace base sheet :start1 into :end1 (+ into (* 4 +tile+))
                                  :start2 from)))))
      (picture:deftexture "tiles"
        :kind :2d-array :width +tile+ :height +tile+ :layers layers
        :levels (mip:mips base +tile+ +tile+ :layers layers)
        :min-filter :nearest-mipmap-linear :mag-filter :nearest
        :wrap-s :clamp-to-edge :wrap-t :clamp-to-edge)
      layers)))

(defparameter *caption*
  (concatenate 'string
               "The engine measured this line and broke it itself, to a "
               "column in the target's own pixels, which is the one thing "
               "a DOM overlay can never be asked to do.")
  "A sentence long enough to need wrapping and mixed enough to prove the
alphabet. Lowercase, capitals and punctuation in one line, because a font that
only ever draws EXIT and three digits is what horror-lge already had.")

(defparameter *label* "cube one")

(defparameter *hud-column* 300
  "How wide the HUD may run, in the offscreen target's pixels. Three hundred of
the target's three hundred and twenty, so a wrapped line stops short of the edge
and a line that did not wrap would visibly run off it.")

(defparameter *hud-at* '(8 24)
  "Where the top left of the HUD goes, in the offscreen target's pixels. Down
from the top edge rather than against it, because the screenshot harness centres
a 720 tall canvas in a viewport about seventy pixels shorter and crops both
ends: text hard against y=0 is text the picture does not contain.")

(defparameter *label-size* 0.60
  "What one line of the world label is, in metres.

CHOSEN SO THE GLYPH IS MAGNIFIED AND NOT MINIFIED, which is the whole difference
between a caption and a smudge. The cell is eight tenths of a line, so this is
0.48 metres tall; at seven metres through a 52 degree lens onto 180 rows that is
about thirteen rows for eight texels, so every texel is a pixel and a half and
the chain under the atlas is never reached. Halve it and the letters go soft,
which is minification doing exactly what minification does.")

(defun declare-font ()
  "The alphabet this engine ships with, rasterised into an R8 sheet.

GENERATED, LIKE THE TILESET IS NOT. The tiles beside this file are a PNG and the
letters are not: FONT:BUILT-IN draws ninety six glyphs out of a table of texels
and builds the chain under them, so a game gets an alphabet without a font file,
a rasteriser or a dependency. PICTURE:PNG-OCTETS is still there for a sheet
somebody drew, and it lands in the same DEFFONT."
  (font:built-in))

(defun hud-text ()
  "The HUD, wrapped by the engine that is about to draw it.

The column is in the target's pixels and the wrap is done here, before a byte is
packed, which is what having metrics on the server is for. The clock is on the
first line so that a still picture says whether the thing is running."
  (format nil "LGE2 TEXT PASS  t=~,1f~%~{~a~^~%~}"
          *clock*
          (font:wrap (font:named font:+built-in+) *caption* *hud-column*)))

(defun hud-draws-frame ()
  "The HUD line as instance rows: one quad a glyph, in the offscreen target's
own pixels, at one unit to the texel.

AT ONE TO ONE AND AT WHOLE PIXELS, which is the whole legibility argument. The
present pass magnifies this target by exactly four, NEAREST, so a glyph drawn on
its own texels comes out four screen pixels a texel and every edge lands on a
pixel boundary. Drawn at 1.5 or at a fractional offset it would be the same
glyph resampled, and resampled at five texels tall is horror-lge's red smear."
  (multiple-value-bind (data count which)
      (text:text-rows (font:named font:+built-in+) (hud-text)
                      :at *hud-at* :colour (list 0.98 0.95 0.80 1.0))
    (view:draws :pass "hud" :mesh text:+quad-mesh+ :instances count
                :layout which :data data)))

(defun label-draws-frame ()
  "The world label, centred over its cube by measuring it.

FONT:MEASURE IS WHY THE CENTRING IS EXACT. Half the measured width to the left
of the anchor puts the string's midpoint on it, whatever the string says. There
is nothing to tune and nothing to re-tune when the words change, which is the
difference between metrics and a number picked by eye."
  (let ((f (font:named font:+built-in+)))
    (multiple-value-bind (wide high) (font:measure f *label* :size *label-size*)
      (declare (ignore high))
      (multiple-value-bind (data count which)
          (text:text-rows f *label* :size *label-size*
                          :at (list (* -0.5 wide) 0.0)
                          :colour (list 1.0 0.85 0.35 1.0))
        (view:draws :pass "label" :mesh text:+quad-mesh+ :instances count
                    :layout which :data data)))))

(defparameter *menu-wide* 156
  "How wide the menu panel is, in the offscreen target's pixels. The wrapping
line inside it is broken to 144 -- this less its padding -- and nothing here
knows that number, which is the whole difference between measuring and guessing.")

(defvar *last-press*
  '()
  "What the last press found, as (message argument id), or an empty list.

Here so a harness can assert that a real click in a real browser reached this
image, rather than that a synthetic event was dispatched somewhere.")

(defun %button (arg text)
  "A box that named a message, with a caption inside it.

There is no button widget. A button is a box with ON and ARG on it and a label
in the middle, and the label is inert -- a press on the caption finds the box
under it, which is what makes the two one thing."
  (wid:box :id arg :on "menu" :arg arg :pad 3
           :align :center :justify :center
           :bg (list 0.16 0.21 0.34 0.95)
           :children (list (wid:label :text text
                                      :fg (list 0.93 0.96 1.0 1.0)))))

(defun hud-depth ()
  "How far down the target the HUD reaches, measured rather than guessed.

The menu sits under it, and what is under it is a question about how many lines
FONT:WRAP decided the caption was -- which this image knows, because it did the
wrapping. Written as a number it would be a number that went stale the first
time somebody edited *CAPTION*."
  (multiple-value-bind (wide high)
      (font:measure (font:named font:+built-in+) (hud-text))
    (declare (ignore wide))
    (+ (second *hud-at*) (ceiling high) 4)))

(defun menu-tree ()
  "The menu, as data.

THE OUTER BOX DECLINES THE MOUSE AND STILL NAMES A MESSAGE. It grows to the
whole target so that JUSTIFY can place the panel down the side of it, which
makes it a widget covering the screen; :POINTER :NONE is what keeps it from
being a button covering the screen. Take the :NONE away and every press in the
picture answers \"layer\" instead of the button under the pointer, which is the
failure a full-screen layer causes in every UI that has no way to say this.

DOWN THE LEFT AND UNDER THE HUD, AND NEITHER OF THOSE IS A NUMBER TYPED HERE.
The empty box above the panel is as tall as the HUD measured out to be, so the
menu moves when the caption's wrap does; and the whole thing is up the picture
rather than against the bottom because the screenshot harness centres a 720 tall
canvas in a viewport about a hundred and forty pixels shorter and crops both
ends, which is the same reason *HUD-AT* is 24 down from the top."
  (wid:box :id "layer" :w :grow :h :grow :dir :column
           :justify :start :align :start :pad 8
           :pointer :none :on "menu" :arg "layer"
           :children
           (list
            (wid:box :id "under-the-hud" :w :grow :h (hud-depth))
            (wid:box :id "menu" :dir :column :gap 4 :pad 6 :w *menu-wide*
                     :bg (list 0.05 0.06 0.11 1.0)
                     :children
                     (list (wid:label :id "title" :text "MENU"
                                      :fg (list 1.0 0.85 0.35 1.0))
                           (wid:label :id "note" :wrap t
                                      :fg (list 0.72 0.78 0.90 1.0)
                                      :text "the engine measured and broke this line itself")
                           (wid:box :id "buttons" :dir :row :gap 4
                                    :children
                                    (list (%button "orbit"
                                                   (if (plusp *orbit*)
                                                       "ORBIT ON" "ORBIT OFF"))
                                          (%button "swing"
                                                   (if (plusp *swing*)
                                                       "ARM ON" "ARM OFF")))))))))

(defun declare-menu ()
  "Declare the menu against the offscreen target's pixels.

Redeclaring is how the menu changes: a pressed button turns a knob and calls
this, the registry says a widget moved, and lge2/game/serve broadcasts the new
draw lists. Nothing here touches a socket."
  (ui:screen "menu"
             :tree (menu-tree)
             :font (font:named font:+built-in+)
             :width *wide* :height *high*))

(defun pressed-at (x y)
  "What the menu found under a press given in CANVAS pixels.

The conversion is here because it is this game that declared both the offscreen
target and the pass that magnifies it onto the canvas, and the ratio between
them is not something lge2/ui/screen can see."
  (ui:pressed (* x (/ (float *wide* 1.0) *canvas-wide*))
              (* y (/ (float *high* 1.0) *canvas-high*))))

(defun %turn (arg)
  "What a button does. Two knobs, both visible in a still picture: the camera
stops, and the arm straightens."
  (cond ((string= arg "orbit")
         (knob:knob :orbit (if (plusp *orbit*) 0.0 0.55)))
        ((string= arg "swing")
         (knob:knob :swing (if (plusp *swing*) 0.0 0.9))))
  (declare-menu))

(defun declare-mesh ()
  (multiple-value-bind (verts indices) (cube-bytes)
    (geometry:defmesh "cube"
      :layout "cube" :verts verts :indices indices
      :bounds (list (- *half*) (- *half*) (- *half*) *half* *half* *half*)))
  (multiple-value-bind (verts indices) (arm-bytes)
    (geometry:defmesh "arm"
      :layout "arm" :verts verts :indices indices
      :bounds (list -3.0 -0.5 -3.0 3.0 3.4 3.0)))
  (values))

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

(defun view-frame ()
  "Where the frame is seen from: a perspective projection matching the offscreen
target's shape, and a camera orbiting the origin.

The aspect is the TARGET's and not the canvas's. The world pass draws into a 320
by 180 framebuffer, and a projection built from the canvas would stretch
everything by whatever the window happened to be."
  (let* ((angle (+ (* *clock* *orbit*) *spin*))
         (eye (m:v3 (* *distance* (s:sin* angle))
                    *eye-height*
                    (* *distance* (s:cos* angle))))
         (camera (m:m4look-at eye (m:v3 0.0 *look-at* 0.0) (m:v3 0.0 1.0 0.0)))
         (projection (m:m4perspective (s:deg 52.0)
                                      (/ (float *wide* 1.0) (float *high* 1.0))
                                      0.1 100.0)))
    (view:view :projection projection :camera camera :eye eye)))

(defun draws-frame ()
  (view:draws :pass "world" :mesh "cube" :instances (length +rows+)
              :layout "cube-rows" :data (rows-bytes)))

(defparameter *step* 0.25
  "How far one press moves the camera. A press and not a hold: what this example
is showing is that an action arrives, and repeating it under a held key would be
a movement model, which is the game's business and not the engine's.")

(defun declare-keys ()
  "Two maps of the same six actions, and the first of them is the live one.

Every key here is an event.code and every action is a keyword this file made up.
Nothing below dispatches on a code, which is the point: the ESDF map is the
identical set of actions one row to the left, and switching between them is
FLY-BY and not an edit anywhere in the game."
  (keymap:defkeymap "wasd"
    ("KeyA" :left) ("ArrowLeft" :left)
    ("KeyD" :right) ("ArrowRight" :right)
    ("KeyW" :closer) ("ArrowUp" :closer)
    ("KeyS" :further) ("ArrowDown" :further)
    ("KeyQ" :higher)
    ("KeyE" :lower))
  (keymap:defkeymap "esdf"
    ("KeyS" :left) ("ArrowLeft" :left)
    ("KeyF" :right) ("ArrowRight" :right)
    ("KeyE" :closer) ("ArrowUp" :closer)
    ("KeyD" :further) ("ArrowDown" :further)
    ("KeyW" :higher)
    ("KeyR" :lower))
  (keymap:use "wasd"))

(defun fly-by (name)
  "Make the map called NAME the live one. Live: a browser already watching is
rebound by the resend and never hears about it."
  (keymap:use name))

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
(defun frames ()
  "Everything this game draws, each under the key that names it on the client.

ONE LIST FOR THE GREETING AND FOR THE TICK. A client that has just arrived and a
client that has been here a minute are then holding the same frames under the same
keys, so the tick immediately after a greeting finds nothing changed and sends
nothing, which is the send a new client used to pay for twice.

THE KEY IS THE SLOT THE FRAME LANDS IN AND NOT A NAME MADE UP HERE.
VIEW:DRAWS-KEY is what lge2/client/render files a draw list under and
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

(defclass stage (game:game) ()
  (:default-initargs :name "stage" :rate 30)
  (:documentation "Three cubes and an arm. Everything it has to say is below and
none of it is lifecycle."))

(defmethod game:setup ((g stage))
  (declare-keys)
  (declare-rig)
  (declare-programs)
  (declare-texture)
  (declare-font)
  (declare-graph)
  (declare-mesh)
  (declare-menu)
  (setf *clock* 0.0 *spin* 0.0 *palette* nil *last-press* '()))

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
  (sock:send-to id (view:grab :lock nil))
  (sock:send-to id (rig-frame))
  (dolist (pair (frames))
    (sock:send-to id (cdr pair) :key (car pair))))

(defmethod game:tick ((g stage) seconds)
  "Advance the clock and offer everything this game draws.

OFFER AND NOT SEND. Each frame is built every tick, because building one is how
the game finds out whether it changed, and each carries the key of the slot it
lands in; a frame whose bytes are what that client is already holding is not
written. The arm's draw list and the world label never change at all, and the HUD
changes when its text does and not thirty times a second."
  (incf *clock* seconds)
  (dolist (pair (frames))
    (sock:broadcast (cdr pair) :key (car pair))))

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
           (incf *spin* (* 0.004 (view:look-dx what))))
          ((not (string= "act" type)) nil)
          ((not (scene:act-down what)) nil)
          ((string= "pointer" (scene:act-name what))
           (multiple-value-bind (on arg which)
               (pressed-at (scene:act-x what) (scene:act-y what))
             (setf *last-press* (list on arg which))
             (when (equal "menu" on) (%turn arg))))
          (t (fly (keymap:action (scene:act-action what)))))))

(defun reshade ()
  "Re-declare the programs.

Nothing else. DEFPROGRAM tells the registry and the engine resends both the
shaders and the graph, because a pass names a program and a client holding the
new source against the old graph would hold two descriptions of one world. This
used to broadcast by hand, and the list of class names it watched was
hand-maintained: add a shader entity, forget to list it, and its edits silently
stopped arriving."
  (declare-programs))
