(defpackage #:arcade
            (:use #:cl)
            (:local-nicknames (#:blob #:lisp-graphics/wire/blob)
                              (#:knob #:lisp-graphics/game/knob)
                              (#:game #:lisp-graphics/game/protocol)
                              (#:frame #:lisp-graphics/wire/frame)
                              (#:layout #:lisp-graphics/gl/layout)
                              (#:target #:lisp-graphics/gl/target)
                              (#:pass #:lisp-graphics/gl/pass)
                              (#:geometry #:lisp-graphics/gl/mesh)
                              (#:program #:lisp-graphics/gl/program)
                              (#:shader #:lisp-graphics/gl/shader)
                              (#:font #:lisp-graphics/gl/font)
                              (#:text #:lisp-graphics/gl/text)
                              (#:keymap #:lisp-graphics/game/keymap)
                              (#:view #:lisp-graphics/wire/view)
                              (#:m #:lisp-graphics/shared/math)
                              (#:s #:lisp-graphics/shared/scalar)
                              (#:app #:lisp-graphics/app)
                              (#:core #:lisp-graphics/core)
                              (#:render #:lisp-graphics/render))
            (:documentation "Three cabinets in a dark room, under one light.

A LIGHTING AND RENDER-TARGET EXAMPLE, and the first thing here whose subject is
how a frame is put together rather than what is in it. Everything visible is one
of four things: a spotlight cone, a mesh built out of boxes, a picture drawn into
a texture by another pass, and lettering measured on the server.

THREE TARGETS FEED ONE ANOTHER, WHICH IS THE PART WORTH READING. LGE's client
binds every target that is not the one being drawn into as a sampler called after
it, so a pass reads another pass's output by declaring uniform sampler2D u_crt
and nothing else anywhere. There is no plumbing to write and no order to state:

  crt      240x96, three 80-pixel screens side by side. A fullscreen pass draws
           pong, invaders and breakout into it out of arithmetic -- no geometry,
           no texture, one triangle.
  marquee  240x32, the three cabinet signs, drawn as TEXT into a texture by the
           same glyph pass the HUD uses. FONT:MEASURE centres each name over its
           own third, so the signs are typeset rather than positioned by eye.
  room     640x360 with depth, where the cabinets and the room are drawn reading
           both of the above. The present pass magnifies it by two.

THE SPOTLIGHT IS A UNIFORM AND NOT A CONSTANT, and so is every number in it. A
slot on a shader entity declares its own uniform, the engine generates the GLSL
declaration and sends the value every tick, and a knob turns it. That path
existed and no example used it; here the cone, its softness, its power and the
three screens' glow are all slots, so the whole look of the room is adjustable
from a REPL against a running browser with nothing rebuilt.

PONG IS SIMULATED HERE AND DRAWN THERE. The ball and both paddles are two vec2
uniforms; the middle screen is the server's ball position, arriving as eight
bytes a tick. The other two screens are functions of u_time, which the engine
sets for every pass. Which of the three is the game and which is a picture is not
something the browser can tell, and that is the arrangement.

Turn it while it runs:

  (arcade:knob :spot-power 3.5)   a harder light
  (arcade:knob :spot-inner 0.99)  a tighter cone
  (arcade:knob :glow 1.4)         more phosphor on the floor
  (arcade:knob :orbit 0.0)        stop the camera
  (arcade:reshade)                after editing a mixin above")
            (:export #:start #:arcade #:knob #:reshade #:fly #:fly-by
                     #:cabinet-bytes #:room-bytes #:rows-bytes #:room-rows-bytes
                     #:view-frame #:draws-frame #:room-draws-frame #:signs-draws-frame
                     #:hud-draws-frame #:hud-text #:sign-rows #:frames #:serve-pong
                     #:lit #:cabinet #:present #:crt #:hud #:play #:room-light
                     #:*ball* #:*paddles* #:+names+))
(in-package #:arcade)

(defparameter *wide* 640
              "The room target, in its own pixels, magnified by two onto the canvas.")
(defparameter *high* 360)
(defparameter *canvas-wide* 1280)
(defparameter *canvas-high* 720)

(defparameter *crt-wide* 240
              "The screens target: three eighty-pixel screens in a row. Eighty is about what
an arcade monitor's short side is worth at this distance, and a screen drawn
larger than it is sampled only looks softer.")
(defparameter *crt-high* 96)

(defparameter *sign-wide* 192
              "The signs target, at twice the screens' width, because a marquee is read and
a screen is only looked at. The names are typeset at size two into it, so a
glyph is four texels across where the tube's pixels are one.")
(defparameter *sign-high* 24)

(defparameter +sign-size+ 10.0
  "How tall a marquee line is, in the signs target's pixels.

SIZE IS WHAT A LINE IS TO BE AND NOT A MULTIPLIER, which is worth writing down
because getting it wrong is silent. FONT:MEASURE and TEXT:TEXT-ROWS both take it
in whatever units the caller is working in, and NIL means the font's own -- one
unit to the texel. Asking for a size of 2 here, meaning twice, asks for lettering
two pixels tall: it is drawn, it is measured, it is centred exactly, and there is
nothing on the marquee to see.")

(defparameter +names+ '("PONG" "INVADERS" "BREAKOUT")
              "What the three marquees say, left to right. The order the cabinets are
declared in and the order their screens are drawn in, and nothing anywhere
converts between the three.")

(defparameter *distance* 4.6)
(defparameter *eye-height* 1.55)
(defparameter *orbit* 0.1)
(defparameter *look-at* 1.35)

(defparameter *spot-height* 3.6)
(defparameter *spot-inner* 0.965
              "The cosine of the angle where the cone is still at full strength.")
(defparameter *spot-outer* 0.82
              "And where it has fallen to nothing. The gap between the two is the soft edge,
and a spotlight whose edge is a step is a stencil.")
(defparameter *spot-power* 7.0)
(defparameter *glow* 1.5
              "How much light the screens themselves throw. The reason to have it at all is
that a dark room lit only from above has black cabinets with bright rectangles
stuck on them, which reads as a decal rather than as a screen.")

(defvar *clock* 0.0)
(defvar *spin* 0.0)

(knob:defknob :distance *distance*)
(knob:defknob :eye-height *eye-height*)
(knob:defknob :orbit *orbit*)
(knob:defknob :look-at *look-at*)
(knob:defknob :spot-height *spot-height*)
(knob:defknob :spot-inner *spot-inner*)
(knob:defknob :spot-outer *spot-outer*)
(knob:defknob :spot-power *spot-power*)
(knob:defknob :glow *glow*)

(defun knob (name value) (knob:knob name value))

;;; Pong, simulated here. Two floats and two floats: the whole of what the
;;; middle screen is, and all of what crosses the wire for it.

(defvar *ball* (list 0.5 0.5))
(defvar *ball-velocity* (list 0.62 0.43))
(defvar *paddles* (list 0.5 0.5))

(defparameter +paddle-speed+ 0.9)
(defparameter +paddle-half+ 0.11)

(defun %toward (was want speed seconds)
  (let ((step (* speed seconds)))
    (cond ((< (abs (- want was)) step) want)
          ((> want was) (+ was step))
          (t (- was step)))))

(defun serve-pong ()
  (setf *ball* (list 0.5 0.5)
        *ball-velocity* (list (if (zerop (random 2)) 0.62 -0.62)
                              (- (random 0.8) 0.4))))

(defun play-pong (seconds)
  "Move the ball, bounce it, and have the paddles chase it.

A HUNDRED LINES OF GAME WOULD BE A HUNDRED LINES ABOUT A GAME. What this is for
is that the middle screen is driven by this image and the other two are driven by
the clock, and that nothing in the browser can tell which is which."
  (let* ((x (+ (first *ball*) (* seconds (first *ball-velocity*))))
         (y (+ (second *ball*) (* seconds (second *ball-velocity*))))
         (dx (first *ball-velocity*))
         (dy (second *ball-velocity*)))
    (when (or (< y 0.04) (> y 0.96))
      (setf dy (- dy) y (max 0.04 (min 0.96 y))))
    (when (and (< x 0.08) (minusp dx)
               (< (abs (- y (first *paddles*))) +paddle-half+))
      (setf dx (- dx) x 0.08
            dy (+ dy (* 0.6 (- y (first *paddles*))))))
    (when (and (> x 0.92) (plusp dx)
               (< (abs (- y (second *paddles*))) +paddle-half+))
      (setf dx (- dx) x 0.92
            dy (+ dy (* 0.6 (- y (second *paddles*))))))
    (setf *ball* (list x y)
          *ball-velocity* (list dx (max -0.9 (min 0.9 dy))))
    (setf *paddles*
          (list (%toward (first *paddles*) y +paddle-speed+ seconds)
                (%toward (second *paddles*) y (* 0.82 +paddle-speed+) seconds)))
    (when (or (< x -0.05) (> x 1.05)) (serve-pong))))

;;; The uniforms. Every number the look of the room is made of is a slot, so the
;;; engine generates the declaration, sends the value and a knob turns it.

(shader:define-shader-entity room-light ()
                             ((spot :initform (vector 0.0 3.6 0.4) :accessor spot :uniform :vec3)
                              (cone :initform (vector 0.965 0.82) :accessor cone :uniform :vec2)
                              (power :initform 7.0 :accessor power :uniform :float)
                              (glow :initform 1.5 :accessor glow :uniform :float)
                              (glow-at :initform (vector (vector -1.55 1.42 0.62)
                                                         (vector 0.0 1.42 0.2)
                                                         (vector 1.55 1.42 0.62))
                                       :accessor glow-at :uniform :vec3 :uniform-count 3)
                              (glow-tint :initform (vector (vector 0.35 1.0 0.55)
                                                           (vector 0.45 0.75 1.0)
                                                           (vector 1.0 0.72 0.35))
                                         :accessor glow-tint :uniform :vec3 :uniform-count 3))
                             (:documentation "What the room is lit by, as one object the tick hands over.

THE POSITIONS ARE HERE AND NOT DERIVED FROM THE INSTANCE ROWS, because a
fragment shader cannot see another instance's row. Three screens throwing light
on a floor is three point lights whose positions happen to coincide with three
cabinets, and the shader is owed them as numbers."))

(defvar *room-light* (make-instance 'room-light))

(shader:define-shader-entity play ()
                             ((ball :initform (vector 0.5 0.5) :accessor ball :uniform :vec2)
                              (paddles :initform (vector 0.5 0.5) :accessor paddles :uniform :vec2))
                             (:documentation "The middle screen's state: where the ball is and where the
two paddles are. Eight floats a tick, and the only thing the browser is told
about a game it is drawing."))

(defvar *play* (make-instance 'play))

;;; Shaders.

(shader:define-shader-entity lit (room-light) ())

(shader:define-class-shader (lit :fragment 10)
                            "vec3 spot_light(vec3 at, vec3 n, vec3 albedo) {"
                            "  vec3 d = at - u_spot;"
                            "  float dist = length(d);"
                            "  vec3 l = d / max(dist, 0.0001);"
                            "  float cone = dot(l, vec3(0.0, -1.0, 0.0));"
                            "  float edge = smoothstep(u_cone.y, u_cone.x, cone);"
                            "  float fall = u_power / (1.0 + 0.09 * dist * dist);"
                            "  float ndl = max(dot(n, -l), 0.0);"
                            "  return albedo * ndl * edge * fall;"
                            "}"
                            "vec3 screen_glow(vec3 at, vec3 n) {"
                            "  vec3 sum = vec3(0.0);"
                            "  for (int i = 0; i < 3; i++) {"
                            "    vec3 d = u_glow_at[i] - at;"
                            "    float dist = length(d);"
                            "    vec3 l = d / max(dist, 0.0001);"
                            "    float ndl = max(dot(n, l), 0.0);"
                            "    float fall = 1.0 / (1.0 + 0.9 * dist * dist);"
                            "    sum += u_glow_tint[i] * ndl * fall;"
                            "  }"
                            "  return sum * u_glow;"
                            "}")

(shader:define-shader-entity crt () ())

(shader:define-class-shader (crt :fragment 20)
                            "vec3 crt_sample(sampler2D sheet, vec2 uv, float which) {"
                            "  vec2 c = uv * 2.0 - 1.0;"
                            "  c *= 1.0 + 0.06 * dot(c, c);"
                            "  if (abs(c.x) > 1.0 || abs(c.y) > 1.0) return vec3(0.0);"
                            "  vec2 curved = c * 0.5 + 0.5;"
                            "  vec2 at = vec2((curved.x + which) / 3.0, curved.y);"
                            "  vec3 phosphor = texture(sheet, at).rgb;"
                            "  float line = 0.72 + 0.28 * sin(curved.y * 190.0);"
                            "  float edge = smoothstep(0.0, 0.06, curved.x)"
                            "             * smoothstep(0.0, 0.06, 1.0 - curved.x)"
                            "             * smoothstep(0.0, 0.05, curved.y)"
                            "             * smoothstep(0.0, 0.05, 1.0 - curved.y);"
                            "  return phosphor * line * edge;"
                            "}")

(shader:define-shader-entity cabinet (lit crt) ())

(shader:define-class-shader (cabinet :vertex)
                            "layout(location = 0) in vec3 a_pos;"
                            "layout(location = 1) in vec3 a_normal;"
                            "layout(location = 2) in vec2 a_uv;"
                            "layout(location = 3) in float a_kind;"
                            "layout(location = 4) in vec3 a_colour;"
                            "layout(location = 5) in vec3 i_at;"
                            "layout(location = 6) in float i_yaw;"
                            "layout(location = 7) in float i_screen;"
                            "layout(location = 8) in vec3 i_tint;"
                            "uniform mat4 u_projection;"
                            "uniform mat4 u_camera;"
                            "out vec3 v_at;"
                            "out vec3 v_normal;"
                            "out vec2 v_uv;"
                            "out vec3 v_colour;"
                            "flat out int v_kind;"
                            "flat out float v_screen;"
                            "void main() {"
                            "  float s = sin(i_yaw);"
                            "  float c = cos(i_yaw);"
                            "  mat3 turn = mat3(c, 0.0, -s, 0.0, 1.0, 0.0, s, 0.0, c);"
                            "  vec3 at = turn * a_pos + i_at;"
                            "  v_at = at;"
                            "  v_normal = turn * a_normal;"
                            "  v_uv = a_uv;"
                            "  v_colour = a_colour * i_tint;"
                            "  v_kind = int(a_kind + 0.5);"
                            "  v_screen = i_screen;"
                            "  gl_Position = u_projection * u_camera * vec4(at, 1.0);"
                            "}")

(shader:define-class-shader (cabinet :fragment 100)
                            "uniform sampler2D u_crt;"
                            "uniform sampler2D u_marquee;"
                            "in vec3 v_at;"
                            "in vec3 v_normal;"
                            "in vec2 v_uv;"
                            "in vec3 v_colour;"
                            "flat in int v_kind;"
                            "flat in float v_screen;"
                            "out vec4 frag;"
                            "void main() {"
                            "  vec3 n = normalize(v_normal);"
                            "  vec3 lit = spot_light(v_at, n, v_colour) + screen_glow(v_at, n)"
                            "           + v_colour * vec3(0.030, 0.034, 0.055);"
                            "  if (v_kind == 1) {"
                            "    vec3 tube = crt_sample(u_crt, v_uv, v_screen);"
                            "    frag = vec4(tube * 1.70 + lit * 0.25, 1.0);"
                            "  } else if (v_kind == 2) {"
                            "    vec2 at = vec2((v_uv.x + v_screen) / 3.0, v_uv.y);"
                            "    float ink = texture(u_marquee, at).r;"
                            "    vec3 sign = mix(vec3(0.16, 0.13, 0.20), v_colour * 1.5, ink);"
                            "    frag = vec4(sign * 0.9 + lit * 0.5, 1.0);"
                            "  } else {"
                            "    frag = vec4(lit, 1.0);"
                            "  }"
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
                            "uniform sampler2D u_room;"
                            "in vec2 v_uv;"
                            "out vec4 frag;"
                            "void main() {"
                            "  vec3 colour = texture(u_room, v_uv).rgb;"
                            "  vec2 off = v_uv - 0.5;"
                            "  float edge = 1.0 - 1.15 * dot(off, off);"
                            "  colour = colour / (colour + vec3(0.75));"
                            "  frag = vec4(colour * edge, 1.0);"
                            "}")

;;; The screens, drawn into a texture by one fullscreen pass. No geometry and
;;; no picture anywhere: three games out of arithmetic, in three thirds.

(shader:define-shader-entity screens (play) ())

(shader:define-class-shader (screens :vertex)
                            "out vec2 v_uv;"
                            "void main() {"
                            "  vec2 corner = vec2(float((gl_VertexID << 1) & 2), float(gl_VertexID & 2));"
                            "  v_uv = corner;"
                            "  gl_Position = vec4(corner * 2.0 - 1.0, 0.0, 1.0);"
                            "}")

(shader:define-class-shader (screens :fragment)
                            "uniform float u_time;"
                            "in vec2 v_uv;"
                            "out vec4 frag;"
                            "float box(vec2 p, vec2 at, vec2 half_size) {"
                            "  vec2 d = abs(p - at) - half_size;"
                            "  return (max(d.x, d.y) < 0.0) ? 1.0 : 0.0;"
                            "}"
                            "vec3 pong(vec2 p) {"
                            "  float ink = box(p, vec2(0.5, 0.5), vec2(0.004, 0.5));"
                            "  ink = max(ink, box(p, vec2(0.06, u_paddles.x), vec2(0.018, 0.11)));"
                            "  ink = max(ink, box(p, vec2(0.94, u_paddles.y), vec2(0.018, 0.11)));"
                            "  ink = max(ink, box(p, u_ball, vec2(0.022, 0.030)));"
                            "  return vec3(0.30, 1.0, 0.45) * ink;"
                            "}"
                            "vec3 invaders(vec2 p) {"
                            "  float march = 0.10 * sin(u_time * 0.9);"
                            "  float drop = 0.06 * floor(mod(u_time * 0.45, 5.0));"
                            "  vec2 grid = vec2(p.x - march, p.y + drop);"
                            "  vec2 cell = fract(grid * vec2(6.0, 7.0));"
                            "  vec2 which = floor(grid * vec2(6.0, 7.0));"
                            "  float rows = step(2.0, which.y) * step(which.y, 5.0);"
                            "  float body = box(cell, vec2(0.5, 0.5), vec2(0.26, 0.20)) * rows;"
                            "  float ship = box(p, vec2(0.5 + 0.30 * sin(u_time * 1.7), 0.09),"
                            "                   vec2(0.055, 0.030));"
                            "  float shot = box(p, vec2(0.5 + 0.30 * sin(u_time * 1.7),"
                            "                           fract(u_time * 0.8) * 0.9 + 0.10),"
                            "                   vec2(0.008, 0.045));"
                            "  return vec3(0.45, 0.80, 1.0) * body"
                            "       + vec3(0.85, 0.95, 1.0) * max(ship, shot);"
                            "}"
                            "vec3 breakout(vec2 p) {"
                            "  vec2 cell = fract(p * vec2(7.0, 12.0));"
                            "  vec2 which = floor(p * vec2(7.0, 12.0));"
                            "  float wall = step(8.0, which.y);"
                            "  float gone = step(0.5, fract(sin(which.x * 12.9 + which.y * 78.2"
                            "                                   + floor(u_time * 0.5)) * 43758.5));"
                            "  float brick = box(cell, vec2(0.5, 0.5), vec2(0.42, 0.30)) * wall * gone;"
                            "  vec3 band = mix(vec3(1.0, 0.55, 0.25), vec3(1.0, 0.85, 0.35),"
                            "                  (which.y - 8.0) / 3.0);"
                            "  float bat = box(p, vec2(0.5 + 0.34 * sin(u_time * 1.3), 0.06),"
                            "                  vec2(0.085, 0.022));"
                            "  float ball = box(p, vec2(0.5 + 0.34 * sin(u_time * 1.3 + 0.6),"
                            "                           0.10 + 0.36 * abs(sin(u_time * 2.1))),"
                            "                   vec2(0.020, 0.026));"
                            "  return band * brick + vec3(1.0, 0.9, 0.7) * max(bat, ball);"
                            "}"
                            "void main() {"
                            "  float which = floor(v_uv.x * 3.0);"
                            "  vec2 p = vec2(fract(v_uv.x * 3.0), v_uv.y);"
                            "  vec3 ink = which < 0.5 ? pong(p)"
                            "           : (which < 1.5 ? invaders(p) : breakout(p));"
                            "  float burn = 0.045 + 0.02 * sin(u_time * 2.0 + which);"
                            "  frag = vec4(ink + burn * vec3(0.10, 0.16, 0.14), 1.0);"
                            "}")

;;; Lettering, in the room's pixels and in the marquee's.

(shader:define-shader-entity hud () ())

(shader:define-class-shader (hud :vertex)
                            "layout(location = 0) in vec2 a_corner;"
                            "layout(location = 1) in vec4 i_rect;"
                            "layout(location = 2) in vec4 i_uv;"
                            "layout(location = 3) in vec4 i_tint;"
                            "uniform vec2 u_resolution;"
                            "out vec2 v_uv;"
                            "out vec4 v_tint;"
                            "void main() {"
                            "  vec2 at = i_rect.xy + a_corner * i_rect.zw;"
                            "  v_uv = mix(i_uv.xy, i_uv.zw, a_corner);"
                            "  v_tint = i_tint;"
                            "  vec2 ndc = vec2(at.x / u_resolution.x * 2.0 - 1.0,"
                            "                  1.0 - at.y / u_resolution.y * 2.0);"
                            "  gl_Position = vec4(ndc, 0.0, 1.0);"
                            "}")

(shader:define-class-shader (hud :fragment)
                            "uniform sampler2D u_font;"
                            "in vec2 v_uv;"
                            "in vec4 v_tint;"
                            "out vec4 frag;"
                            "void main() {"
                            "  float ink = texture(u_font, v_uv).r;"
                            "  if (ink < 0.35) discard;"
                            "  frag = vec4(v_tint.rgb, v_tint.a * ink);"
                            "}")

(defun declare-programs ()
  "Every program, and every uniform each of them is to be written.

A SAMPLER FOR ANOTHER TARGET HAS TO BE NAMED HERE. The client binds every target
that is not the one being drawn into and sets a sampler called after it, but it
sets it by looking the name up in the list this program declared -- so a shader
that reads u_room without saying so has a sampler nothing writes, which is not
an error and does not stay unbound: it reads texture unit zero, and unit zero is
whichever target happened to be bound first. The present pass showed the arcade
screens full-screen, magnified, and every part of that was working as designed."
  (shader:entity-program 'cabinet
                         :uniforms (list "u_projection" "u_camera"
                                         "u_crt" "u_marquee"))
  (shader:entity-program 'screens :uniforms (list "u_time"))
  (shader:entity-program 'present :uniforms (list "u_room"))
  (shader:entity-program 'hud :uniforms (list "u_resolution" "u_font")))

(defun reshade ()
  "Re-declare the programs after editing a mixin above. The registry says a
program moved and every connected browser relinks."
  (declare-programs)
  (values))

;;; Geometry, built out of boxes. A cabinet is eight of them and a screen.

(defun %f32 (out x)
  (let ((bits (blob:single-bits (float x 1.0))))
    (dotimes (i 4)
      (vector-push-extend (ldb (byte 8 (* i 8)) bits) out))))

(defun %vertex (verts at normal uv kind colour)
  (dolist (n at) (%f32 verts n))
  (dolist (n normal) (%f32 verts n))
  (dolist (n uv) (%f32 verts n))
  (%f32 verts kind)
  (dolist (c colour) (vector-push-extend c verts))
  (vector-push-extend 0 verts))

(defparameter +winding+ '(0 1 2 0 2 3))

(defun %quad (verts indices base corners normal kind colour)
  "Four corners counter-clockwise seen from outside, with uv 0,0 at the first.

Wound the other way round the face is culled, which reads as a hole in a solid
thing rather than as a sign flip, so every caller below states its corners in
this order and the normal it means."
  (let ((uvs '((0.0 0.0) (1.0 0.0) (1.0 1.0) (0.0 1.0))))
    (loop :for corner :in corners
          :for uv :in uvs
          :do (%vertex verts corner normal uv kind colour))
    (dolist (k +winding+) (vector-push-extend (+ base k) indices))
    (+ base 4)))

(defun %box (verts indices base lo hi kind colour)
  "A box from LO to HI, six quads, outward normals."
  (destructuring-bind (x0 y0 z0) lo
                      (destructuring-bind (x1 y1 z1) hi
                                          (let ((at base))
                                            (setf at (%quad verts indices at
                                                            (list (list x0 y0 z1) (list x1 y0 z1)
                                                                  (list x1 y1 z1) (list x0 y1 z1))
                                                            '(0.0 0.0 1.0) kind colour))
                                            (setf at (%quad verts indices at
                                                            (list (list x1 y0 z0) (list x0 y0 z0)
                                                                  (list x0 y1 z0) (list x1 y1 z0))
                                                            '(0.0 0.0 -1.0) kind colour))
                                            (setf at (%quad verts indices at
                                                            (list (list x1 y0 z1) (list x1 y0 z0)
                                                                  (list x1 y1 z0) (list x1 y1 z1))
                                                            '(1.0 0.0 0.0) kind colour))
                                            (setf at (%quad verts indices at
                                                            (list (list x0 y0 z0) (list x0 y0 z1)
                                                                  (list x0 y1 z1) (list x0 y1 z0))
                                                            '(-1.0 0.0 0.0) kind colour))
                                            (setf at (%quad verts indices at
                                                            (list (list x0 y1 z1) (list x1 y1 z1)
                                                                  (list x1 y1 z0) (list x0 y1 z0))
                                                            '(0.0 1.0 0.0) kind colour))
                                            (setf at (%quad verts indices at
                                                            (list (list x0 y0 z0) (list x1 y0 z0)
                                                                  (list x1 y0 z1) (list x0 y0 z1))
                                                            '(0.0 -1.0 0.0) kind colour))
                                            at))))

(defparameter +body+ '(96 100 122))
(defparameter +panel+ '(62 66 86))
(defparameter +bezel+ '(20 20 26))
(defparameter +sign+ '(210 210 220))

(defun cabinet-bytes ()
  "One cabinet: a lower body, a control panel, an upper body, a bezel around a
screen, a marquee over it, and a coin door.

KIND IS A NUMBER ON THE VERTEX AND THAT IS THE WHOLE MATERIAL SYSTEM. 0 is
painted metal, 1 is the tube, 2 is the lit sign, 3 is the panel. One mesh, one
draw call, and a fragment shader with three arms."
  (let ((verts (make-array 0 :element-type '(unsigned-byte 8)
                           :adjustable t :fill-pointer 0))
        (indices (make-array 0 :element-type '(unsigned-byte 32)
                             :adjustable t :fill-pointer 0))
        (at 0))
    (setf at (%box verts indices at '(-0.36 0.0 -0.3) '(0.36 0.92 0.3)
                   0.0 +body+))
    (setf at (%box verts indices at '(-0.36 0.86 0.24) '(0.36 1.02 0.56)
                   3.0 +panel+))
    (setf at (%box verts indices at '(-0.36 0.92 -0.3) '(0.36 1.94 0.18)
                   0.0 +body+))
    (setf at (%box verts indices at '(-0.32 1.12 0.16) '(0.32 1.66 0.21)
                   0.0 +bezel+))
    (setf at (%quad verts indices at
                    '((-0.27 1.17 0.215) (0.27 1.17 0.215)
                      (0.27 1.61 0.215) (-0.27 1.61 0.215))
                    '(0.0 0.0 1.0) 1.0 '(255 255 255)))
    (setf at (%box verts indices at '(-0.36 1.94 -0.26) '(0.36 2.2 0.14)
                   0.0 +bezel+))
    (setf at (%quad verts indices at
                    '((-0.33 1.98 0.145) (0.33 1.98 0.145)
                      (0.33 2.16 0.145) (-0.33 2.16 0.145))
                    '(0.0 0.0 1.0) 2.0 +sign+))
    (setf at (%box verts indices at '(-0.11 0.3 0.28) '(0.11 0.52 0.32)
                   3.0 +panel+))
    (values (coerce verts '(simple-array (unsigned-byte 8) (*)))
            (coerce indices '(simple-array (unsigned-byte 32) (*))))))

(defparameter +floor+ '(84 84 94)
              "The floor is the only large flat thing in the room, so it is what the cone
actually reads on. Dark enough to be a floor and light enough to be a pool.")
(defparameter +wall+ '(38 38 48))

(defun room-bytes ()
  "The room, as five quads facing inward. Dark, because everything it is for is
what one light does to it."
  (let ((verts (make-array 0 :element-type '(unsigned-byte 8)
                           :adjustable t :fill-pointer 0))
        (indices (make-array 0 :element-type '(unsigned-byte 32)
                             :adjustable t :fill-pointer 0))
        (at 0))
    (setf at (%quad verts indices at
                    '((-7.0 0.0 5.0) (7.0 0.0 5.0) (7.0 0.0 -5.0) (-7.0 0.0 -5.0))
                    '(0.0 1.0 0.0) 4.0 +floor+))
    (setf at (%quad verts indices at
                    '((-7.0 0.0 -4.6) (7.0 0.0 -4.6)
                      (7.0 4.4 -4.6) (-7.0 4.4 -4.6))
                    '(0.0 0.0 1.0) 5.0 +wall+))
    (setf at (%quad verts indices at
                    '((-6.2 0.0 5.0) (-6.2 0.0 -4.6)
                      (-6.2 4.4 -4.6) (-6.2 4.4 5.0))
                    '(1.0 0.0 0.0) 5.0 +wall+))
    (setf at (%quad verts indices at
                    '((6.2 0.0 -4.6) (6.2 0.0 5.0)
                      (6.2 4.4 5.0) (6.2 4.4 -4.6))
                    '(-1.0 0.0 0.0) 5.0 +wall+))
    (setf at (%quad verts indices at
                    '((-7.0 4.4 -4.6) (7.0 4.4 -4.6)
                      (7.0 4.4 5.0) (-7.0 4.4 5.0))
                    '(0.0 -1.0 0.0) 5.0 +wall+))
    (values (coerce verts '(simple-array (unsigned-byte 8) (*)))
            (coerce indices '(simple-array (unsigned-byte 32) (*))))))

(defparameter +cabinets+
              '((-1.55 0.62 0 (1.0 0.62 0.55))
                (0.0 0.2 1 (0.55 0.7 1.0))
                (1.55 -0.62 2 (1.0 0.86 0.55)))
              "Where each cabinet stands on x, how far it is turned in radians, which third
of the screens texture is its own, and the colour its paint and its sign are
multiplied by. The z comes from the turn, so the three of them stand on an arc
facing the middle rather than in a row.")

(defun rows-bytes ()
  "One instance row a cabinet: where it is, how it is turned, which screen it
shows and its colour."
  (let ((out (make-array 0 :element-type '(unsigned-byte 8)
                         :adjustable t :fill-pointer 0)))
    (dolist (row +cabinets+ (coerce out '(simple-array (unsigned-byte 8) (*))))
      (destructuring-bind (x yaw screen tint) row
                          (%f32 out x)
                          (%f32 out 0.0)
                          (%f32 out (* -0.42 (abs x)))
                          (%f32 out yaw)
                          (%f32 out (float screen 1.0))
                          (dolist (c tint) (%f32 out c))))))

(defun room-rows-bytes ()
  (let ((out (make-array 0 :element-type '(unsigned-byte 8)
                         :adjustable t :fill-pointer 0)))
    (%f32 out 0.0) (%f32 out 0.0) (%f32 out 0.0)
    (%f32 out 0.0)
    (%f32 out 0.0)
    (%f32 out 1.0) (%f32 out 1.0) (%f32 out 1.0)
    (coerce out '(simple-array (unsigned-byte 8) (*)))))

;;; The graph.

(defun declare-graph ()
  (text:declare-text)
  (layout:deflayout "solid"
                    (pos 3 :f32)
                    (normal 3 :f32)
                    (uv 2 :f32)
                    (kind 1 :f32)
                    (colour 3 :u8 :normalise t))
  (layout:deflayout "solid-rows"
                    (at 3 :f32)
                    (yaw 1 :f32)
                    (screen 1 :f32)
                    (tint 3 :f32))
  (target:deftarget "screen" :width *canvas-wide* :height *canvas-high*)
  (target:deftarget "crt" :width *crt-wide* :height *crt-high* :colour :rgba8)
  (target:deftarget "marquee" :width *sign-wide* :height *sign-high*
                    :colour :rgba8)
  (target:deftarget "room" :width *wide* :height *high*
                    :colour :rgba8 :depth t)
  (pass:defpass "arcade"
                :program "screens" :target "crt" :priority 5 :kind :fullscreen
                :clear (list 0.0 0.0 0.0 1.0) :clear-mask (list :colour)
                :depth-test nil :depth-write nil :cull nil :blend nil)
  (pass:defpass "signs"
                :program "hud" :target "marquee" :priority 6 :kind :draws
                :clear (list 0.0 0.0 0.0 1.0) :clear-mask (list :colour)
                :depth-test nil :depth-write nil :cull nil :blend :alpha
                :textures (list (cons font:+built-in-texture+ "u_font")))
  (pass:defpass "world"
                :program "cabinet" :target "room" :priority 10 :kind :draws
                :clear (list 0.012 0.013 0.02 1.0) :clear-mask (list :colour :depth)
                :depth-test t :depth-func :lequal :depth-write t
                :cull :back :winding :ccw :blend nil)
  (pass:defpass "hud"
                :program "hud" :target "room" :priority 18 :kind :draws
                :depth-test nil :depth-write nil :cull nil :blend :alpha
                :textures (list (cons font:+built-in-texture+ "u_font")))
  (pass:defpass "present"
                :program "present" :target "screen" :priority 20 :kind :fullscreen
                :clear (list 0.0 0.0 0.0 1.0) :clear-mask (list :colour)
                :depth-test nil :depth-write nil :cull nil :blend nil))

(defun declare-meshes ()
  (multiple-value-bind (verts indices) (cabinet-bytes)
                       (geometry:defmesh "cabinet"
                                         :layout "solid" :verts verts :indices indices
                                         :bounds (list -0.4 0.0 -0.4 0.4 2.2 0.6)))
  (multiple-value-bind (verts indices) (room-bytes)
                       (geometry:defmesh "room"
                                         :layout "solid" :verts verts :indices indices
                                         :bounds (list -7.0 0.0 -5.0 7.0 4.4 5.0)))
  (values))

;;; What goes on the wire.

(defun sign-rows ()
  "The three marquee names as one draw list, each centred over its own third.

THREE STRINGS IN ONE FRAME, and the reason it works is that a glyph row carries
its own rectangle: TEXT-ROWS answers rows in the target's pixels, so three calls
at three offsets concatenate into one instance blob under one layout. Sending
them as three frames would need three passes, because a draw list is keyed on
the client by its pass and its mesh and the second would replace the first.

FONT:MEASURE IS WHY THEY ARE CENTRED and not merely placed. Each name is a
different length and each sits over sixty-four pixels of its own, and nothing
here knows how wide a letter is.

SIXTY-FOUR AND NOT MORE, BECAUSE A SIGN IS MINIFIED AND NOT MAGNIFIED. The face
it lands on is about sixty of the room target's pixels across, so a marquee drawn
at a hundred and sixty texels is sampled at less than a texel a pixel and the
strokes break up. A bigger texture made the lettering worse, which is the
opposite of what asking for more resolution is meant to do."
  (let* ((f (font:named font:+built-in+))
         (blobs '())
         (count 0)
         (which nil))
    (loop :for name :in +names+
          :for i :from 0
          :do (multiple-value-bind (wide high) (font:measure f name :size +sign-size+)
                                   (multiple-value-bind (data n layout)
                                                        (text:text-rows f name :size +sign-size+
                                                                        :at (list (+ (* i 64)
                                                                                     (floor (- 64 wide) 2))
                                                                                  (floor (- *sign-high* high) 2))
                                                                        :colour (list 1.0 1.0 1.0 1.0))
                                                        (push data blobs)
                                                        (incf count n)
                                                        (setf which layout))))
    (values (apply #'concatenate '(simple-array (unsigned-byte 8) (*))
                   (nreverse blobs))
            count
            which)))

(defparameter *hud-at* '(12 46)
              "Where the HUD starts, in the room target's pixels. Down far enough that the
screenshot harness, which crops a 720 tall canvas to about 580, keeps it.")

(defun hud-text ()
  (format nil "LGE ARCADE   t=~,1f  spot=~,2f/~,2f  glow=~,2f~%~
               three targets: a fullscreen pass draws the tubes, a text pass ~
               types the signs, and the room reads both"
          *clock* *spot-inner* *spot-outer* *glow*))

;;; Keys.

(defparameter *step* 0.3)

(defun declare-keys ()
  (keymap:defkeymap "wasd"
                    ("KeyA" :left) ("ArrowLeft" :left)
                    ("KeyD" :right) ("ArrowRight" :right)
                    ("KeyW" :closer) ("ArrowUp" :closer)
                    ("KeyS" :further) ("ArrowDown" :further)
                    ("KeyQ" :higher) ("KeyE" :lower)
                    ("Space" :orbit))
  (keymap:defkeymap "esdf"
                    ("KeyS" :left) ("ArrowLeft" :left)
                    ("KeyF" :right) ("ArrowRight" :right)
                    ("KeyE" :closer) ("ArrowUp" :closer)
                    ("KeyD" :further) ("ArrowDown" :further)
                    ("KeyW" :higher) ("KeyR" :lower)
                    ("Space" :orbit))
  (keymap:use "wasd"))

(defun fly-by (name) (keymap:use name))

(defun fly (action)
  (case action
        (:left (decf *spin* *step*))
        (:right (incf *spin* *step*))
        (:closer (knob:knob :distance (max 2.2 (- *distance* 0.4))))
        (:further (knob:knob :distance (min 14.0 (+ *distance* 0.4))))
        (:higher (knob:knob :eye-height (min 3.4 (+ *eye-height* 0.2))))
        (:lower (knob:knob :eye-height (max 0.4 (- *eye-height* 0.2))))
        (:orbit (knob:knob :orbit (if (plusp *orbit*) 0.0 0.10))))
  action)

;;; The game.

(defun hud-rows ()
  (multiple-value-bind (data count which)
                       (text:text-rows (font:named font:+built-in+)
                                       (format nil "~{~a~^~%~}"
                                               (font:wrap (font:named font:+built-in+)
                                                          (hud-text) 560))
                                       :at *hud-at* :colour (list 0.86 0.90 1.0 1.0))
                       (values data count which)))

(defun view-matrices ()
  (let* ((angle (+ (* *clock* *orbit*) *spin*))
         (eye (m:v3 (* *distance* (s:sin* angle))
                    *eye-height*
                    (* *distance* (s:cos* angle))))
         (camera (m:m4look-at eye (m:v3 0.0 *look-at* 0.0) (m:v3 0.0 1.0 0.0)))
         (projection (m:m4perspective (s:deg 46.0)
                                      (/ (float *wide* 1.0) (float *high* 1.0))
                                      0.1 100.0)))
    (values camera projection eye)))

(defclass arcade (game:game) ()
  (:default-initargs :name "arcade" :rate 30)
  (:documentation "Three cabinets in a dark room. Everything it has to say is
above and none of it is lifecycle."))

(defmethod game:setup ((g arcade))
           (declare-keys)
           (declare-programs)
           (font:built-in)
           (declare-graph)
           (declare-meshes)
           (serve-pong)
           (setf *clock* 0.0 *spin* 0.0))

(defmethod game:shading ((g arcade))
           "Where each pass's uniforms are read from.

TWO OBJECTS AND TWO PASSES. The screens pass is handed the ball and the paddles;
the world pass is handed the light. Both are ordinary instances whose slots
happen to declare uniforms, and the engine reads them every tick -- which is why
SETF on any of these slots from a REPL is visible on the next frame with no verb
to remember."
           (setf (ball *play*) (vector (float (first *ball*) 1.0)
                                       (float (second *ball*) 1.0))
                 (paddles *play*) (vector (float (first *paddles*) 1.0)
                                          (float (second *paddles*) 1.0))
                 (spot *room-light*) (vector 0.0 (float *spot-height* 1.0) 0.35)
                 (cone *room-light*) (vector (float *spot-inner* 1.0)
                                             (float *spot-outer* 1.0))
                 (power *room-light*) (float *spot-power* 1.0)
                 (glow *room-light*) (float *glow* 1.0))
           (list (cons "arcade" *play*)
                 (cons "world" *room-light*)))

(defmethod game:tick ((g arcade) seconds)
  (incf *clock* seconds)
  (play-pong seconds))

(defmethod core:enter ((g arcade) (host app:context))
  (keymap:bind-actions host))

(defmethod core:handle-event ((g arcade) event)
  (cond ((keywordp event) (fly event))
        (t (return-from core:handle-event (call-next-method))))
  (core:invalidate g))

(defmethod core:render ((g arcade) (host app:context))
  (multiple-value-bind (view projection eye) (view-matrices)
    (render:camera host :view view :projection projection :eye eye))
  (dolist (pair (game:shading g)) (render:shade host (car pair) (cdr pair)))
  (render:draw host "cabinets" :pass "world" :mesh "cabinet" :instances (length +cabinets+)
               :layout "solid-rows" :data (rows-bytes))
  (render:draw host "room" :pass "world" :mesh "room" :instances 1
               :layout "solid-rows" :data (room-rows-bytes))
  (multiple-value-bind (data count layout) (hud-rows)
    (render:draw host "hud" :pass "hud" :mesh text:+quad-mesh+
                 :layout layout :instances count :data data))
  (multiple-value-bind (data count layout) (sign-rows)
    (render:draw host "signs" :pass "signs" :mesh text:+quad-mesh+
                 :layout layout :instances count :data data)))

(defmethod lisp-graphics/app/runtime:initial-bindings ((root arcade))
  (list (cons '*clock* 0.0) (cons '*spin* 0.0)
        (cons '*ball* (copy-list *ball*)) (cons '*paddles* (copy-list *paddles*))
        (cons '*ball-velocity* (copy-list *ball-velocity*))
        (cons '*play* (make-instance 'play)) (cons '*room-light* (make-instance 'room-light))))

(defun start ()
  (app:run (lambda () (make-instance 'arcade)) :backend :sdl :title "Arcade"))
