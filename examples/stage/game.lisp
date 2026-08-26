(defpackage #:stage
  (:use #:cl)
  (:local-nicknames (#:blob #:lge2/wire/blob)
                    (#:layout #:lge2/gl/layout)
                    (#:target #:lge2/gl/target)
                    (#:pass #:lge2/gl/pass)
                    (#:geometry #:lge2/gl/mesh)
                    (#:program #:lge2/gl/program)
                    (#:picture #:lge2/gl/texture)
                    (#:shader #:lge2/gl/shader)
                    (#:view #:lge2/wire/view)
                    (#:scene #:lge2/wire/scene)
                    (#:m #:lge2/shared/math)
                    (#:s #:lge2/shared/scalar)
                    (#:actors #:lge2/run/actors)
                    (#:sock #:lge2/serve/socket))
  (:documentation "Three cubes, an offscreen target, and no client code.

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

Turn it while it runs:

  (stage:knob :distance 8.0)     stand further back
  (stage:knob :orbit 0.0)        stop the camera
  (stage:reshade)                after editing a shader mixin")
  (:export #:start #:stop #:knob #:knobs #:reshade #:tick #:greet
           #:cube-bytes #:rows-bytes #:view-frame #:draws-frame
           #:lit #:cube #:present))
(in-package #:stage)

(defparameter *rate* 30)
(defparameter *wide* 320
  "The offscreen target's width. Small on purpose: a present pass magnifying a
low-resolution target is the one thing in a screenshot that cannot be a
coincidence.")
(defparameter *high* 180)
(defparameter *canvas-wide* 1280)
(defparameter *canvas-high* 720)
(defparameter *distance* 6.4)
(defparameter *eye-height* 2.6)
(defparameter *orbit* 0.55)
(defparameter *half* 0.5)

(defvar *clock* 0.0)
(defvar *spin* 0.0)

(defparameter *knobs*
  '((:distance . *distance*) (:eye-height . *eye-height*)
    (:orbit . *orbit*) (:half . *half*))
  "Every number worth turning while it runs, by the name you turn it under.")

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

(defun knobs ()
  (mapcar (lambda (pair) (list (car pair) (symbol-value (cdr pair)))) *knobs*))

(defun knob (name value)
  "Set one of *KNOBS* while it runs."
  (let ((place (cdr (assoc name *knobs*))))
    (unless place
      (error "no knob called ~s; there is ~{~s~^ ~}" name (mapcar #'car *knobs*)))
    (setf (symbol-value place) (float value 1.0))))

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

(defun declare-programs ()
  (shader:entity-program 'cube
                         :uniforms (list "u_projection" "u_camera" "u_tiles"))
  (shader:entity-program 'present :uniforms (list "u_offscreen")))

(defun declare-graph ()
  "The layouts, the target and the passes.

The vertex row is twelve bytes of position, twelve of normal and three of
normalised colour, and the layout makes that a stride of twenty eight. The
instance row is six floats. Nothing here says twenty eight and nothing on the
client says it either: the number is derived once and travels."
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
  (target:deftarget "offscreen"
    :width *wide* :height *high* :colour :rgba8 :depth t)
  (pass:defpass "world"
    :program "cube" :target "offscreen" :priority 10 :kind :draws
    :clear (list 0.07 0.08 0.13 1.0) :clear-mask (list :colour :depth)
    :depth-test t :depth-func :lequal :depth-write t
    :cull :back :winding :ccw :blend nil
    :textures (list (cons "tiles" "u_tiles")))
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
        :levels (picture:mips base +tile+ +tile+ :layers layers)
        :min-filter :nearest-mipmap-linear :mag-filter :nearest
        :wrap-s :clamp-to-edge :wrap-t :clamp-to-edge)
      layers)))

(defun declare-mesh ()
  (multiple-value-bind (verts indices) (cube-bytes)
    (geometry:defmesh "cube"
      :layout "cube" :verts verts :indices indices
      :bounds (list (- *half*) (- *half*) (- *half*) *half* *half* *half*))))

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
         (camera (m:m4look-at eye (m:v3 0.0 0.0 0.0) (m:v3 0.0 1.0 0.0)))
         (projection (m:m4perspective (s:deg 52.0)
                                      (/ (float *wide* 1.0) (float *high* 1.0))
                                      0.1 100.0)))
    (view:view :projection projection :camera camera :eye eye)))

(defun draws-frame ()
  (view:draws :pass "world" :mesh "cube" :instances (length +rows+)
              :layout "cube-rows" :data (rows-bytes)))

(defun config-frame ()
  "How big the canvas is.

The only thing this game has to say about the page. CONFIG is the sprite path's
frame and the canvas size is the one field of it that means something to a game
with a render graph; a render frame that carried its own canvas size would be a
better place for it, and there is not one yet."
  (scene:config :width *canvas-wide* :height *canvas-high*
                :clear (vector 0.0 0.0 0.0) :program "" :shape ""))

(defun greet (id)
  "Everything a new arrival needs, in the order the contract says.

SHADERS before RENDER, because a pass names a program, and TEXTURE before RENDER
for the same reason. Not before DRAWS -- before RENDER. The draw loop starts at
boot and runs on every frame the browser offers, so a graph that lands one frame
ahead of a texture it binds is a pass drawing with an unbound sampler, and the
complaint it makes is correct and is about an ordering this file controls. RENDER before MESH and
before DRAWS, because a mesh and a draw list name a layout and a draw list names
a pass. A frame naming something the client does not hold is dropped with a
complaint, which is loud and is still a frame that did not draw."
  (sock:send-to id (config-frame))
  (sock:send-to id (program:frame))
  (dolist (f (picture:frames)) (sock:send-to id f))
  (sock:send-to id (pass:frame))
  (dolist (f (geometry:frames)) (sock:send-to id f))
  (sock:send-to id (view-frame))
  (sock:send-to id (draws-frame)))

(defun tick (seconds)
  (incf *clock* seconds)
  (sock:broadcast (view-frame))
  (sock:broadcast (draws-frame)))

(defun reshade ()
  (declare-programs)
  (sock:broadcast (program:frame))
  (sock:broadcast (pass:frame)))

(defun watch-shaders ()
  "Resend whenever one of this game's shader classes moves.

The render frame goes out with the programs, because a pass names a program by
name and a client that took the new source and not the new graph would be
holding two descriptions of the same thing."
  (shader:watch :stage
                (lambda (name)
                  (when (member name (list 'lit 'cube 'present))
                    (reshade)))))

(defun start (&key (port 8080))
  (declare-programs)
  (declare-texture)
  (declare-graph)
  (declare-mesh)
  (setf *clock* 0.0 *spin* 0.0)
  (actors:boot)
  (sock:on "look"
           (lambda (id frame)
             (declare (ignore id))
             (incf *spin* (* 0.004 (view:look-dx frame)))))
  (setf sock:*on-join* #'greet)
  (sock:start :port port)
  (watch-shaders)
  (actors:repeat (/ 1.0 *rate*) #'tick :as :stage :what "the stage tick")
  (format t "~&; stage: http://localhost:~a  -- three cubes through a ~dx~d ~
             target, click and move the mouse~%"
          port *wide* *high*)
  t)

(defun stop ()
  (actors:cancel :stage)
  (shader:unwatch :stage)
  (sock:stop)
  (actors:leave)
  t)
