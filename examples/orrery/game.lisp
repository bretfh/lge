(defpackage #:orrery
  (:use #:cl #:lge2/ecs/component #:lge2/ecs/iterate)
  (:local-nicknames (#:blob #:lge2/wire/blob)
                    (#:knob #:lge2/game/knob)
                    (#:game #:lge2/game/protocol)
                    (#:frame #:lge2/wire/frame)
                    (#:layout #:lge2/gl/layout)
                    (#:target #:lge2/gl/target)
                    (#:pass #:lge2/gl/pass)
                    (#:geometry #:lge2/gl/mesh)
                    (#:obj #:lge2/gl/obj)
                    (#:program #:lge2/gl/program)
                    (#:shader #:lge2/gl/shader)
                    (#:font #:lge2/gl/font)
                    (#:text #:lge2/gl/text)
                    (#:sound #:lge2/audio/sound)
                    (#:keymap #:lge2/game/keymap)
                    (#:wid #:lge2/ui/widget)
                    (#:uidraw #:lge2/ui/draw)
                    (#:ui #:lge2/ui/screen)
                    (#:world #:lge2/ecs/world)
                    (#:store #:lge2/ecs/store)
                    (#:sys #:lge2/ecs/system)
                    (#:view #:lge2/wire/view)
                    (#:scene #:lge2/wire/scene)
                    (#:m #:lge2/shared/math)
                    (#:s #:lge2/shared/scalar)
                    (#:sock #:lge2/serve/socket))
  (:documentation "Every part of the engine at once, in one picture.

The other three examples each show one thing: bounce is the smallest game there
is, flock is the ECS under load, stage is the 3D layer and the skin. This is the
one to point at, and the only claim it makes is that the parts compose -- a
simulation in component storage, drawn as instances of a mesh read off disk,
with sound, lettering, a menu and a keymap over it, and not a line of client
code anywhere.

WHAT EACH PART CONTRIBUTES, SINCE THE POINT IS THAT THEY ARE SEPARABLE:

  the ECS      three components and one system move the bodies. Nothing in
               lge2 knows they exist: the tick reads columns and packs rows,
               which is the only place the simulation touches the renderer.
  the loader   the mesh is examples/orrery/body.obj, read at setup under a
               declared layout. Every other mesh in this tree is generated,
               and a renderer that can only draw what this image generated is
               not a renderer.
  instancing   one draw call for every body. The vertex buffer is the shape and
               the instance row is what differs, which is the whole division.
  the sound    a chime when a body passes in front, thrown per body so the
               throttle counts them apart. The clip is a WAV this file builds
               out of arithmetic -- no audio file exists on this disk -- and it
               reaches the browser over HTTP because it is over the inline
               limit. No audio byte has ever been on the socket.
  the text     a HUD in the target's own pixels, wrapped by the engine, and a
               world-space label centred on the sun by measuring it.
  the widgets  a menu declared as data, laid out and hit-tested on the server.
               A press changes the simulation and the menu redeclares itself.
  the keymap   every key is bound to an action this file named. There is no
               event.code below DECLARE-KEYS.

THE SIMULATION IS SERVER-SIDE BECAUSE THIS GAME CHOSE THAT, AND THE ENGINE HAS
NO OPINION. What crosses the wire is a view, a draw list and the rows behind it.
A game that ran its bodies in the browser would send the same three things from
somewhere else, and nothing under src/ would know the difference.

Turn it while it runs:

  (orrery:knob :bodies 96)       repopulate the world
  (orrery:knob :rate 0.0)        stop time
  (orrery:knob :tilt 0.9)        steepen the orbits
  (orrery:chime)                 hear it on purpose
  (orrery:fly-by \"esdf\")         the same actions, one row left
  (orrery:reshade)               after editing a shader mixin")
  (:export #:orrery #:knob #:reshade #:chime #:fly #:fly-by
           #:populate #:advance #:rows-bytes #:body-count
           #:hud-text #:menu-tree #:declare-menu #:pressed-at #:*last-press*
           #:view-frame #:draws-frame #:label-draws-frame #:hud-draws-frame
           #:wav-octets #:declare-sound #:frames
           #:lit #:body #:present #:panel #:hud #:label
           #:orbit #:place #:look))
(in-package #:orrery)

(defparameter *wide* 640
  "The offscreen target, in its own pixels. Twice stage's, because this picture
has more in it and a glyph is the same size either way.")
(defparameter *high* 360)
(defparameter *canvas-wide* 1280)
(defparameter *canvas-high* 720)

(defparameter *rate* 1.0
  "How fast the orrery runs. Zero is a still picture and everything else keeps
drawing, which is what a pause in a live engine should be.")
(defparameter *bodies* 64)
(defparameter *tilt* 0.42)
(defparameter *distance* 15.0)
(defparameter *eye-height* 5.5)
(defparameter *orbit* 0.22)
(defparameter *sun* 1.15
  "How big the thing in the middle is. It is the same mesh as everything else.")

(defvar *clock* 0.0)
(defvar *spin* 0.0)
(defvar *chimes* 0)
(defvar *sounding* t)

(knob:defknob :rate *rate*)
(knob:defknob :tilt *tilt* :after (lambda () (populate)))
(knob:defknob :bodies *bodies* :after (lambda () (populate)))
(knob:defknob :distance *distance*)
(knob:defknob :eye-height *eye-height*)
(knob:defknob :orbit *orbit*)
(knob:defknob :sun *sun*)

(defun knob (name value) (knob:knob name value))

;;; The simulation. Three components and one system, and the only thing the
;;; renderer ever learns about them is a blob of instance rows.

(defcomponent orbit (radius :f32) (speed :f32) (phase :f32) (lean :f32)
                   (ring :f32))
(defcomponent place (x :f32) (y :f32) (z :f32) (size :f32))
(defcomponent look (r :f32) (g :f32) (b :f32) (warm :f32))

(defparameter +rings+ 5
  "How many orbits the bodies are shared out between. Rings rather than a cloud,
because a still picture of a cloud says nothing about whether it is moving and a
still picture of rings says which way.")

(defun %ring-radius (ring)
  (+ 2.6 (* 2.1 ring)))

(defun populate (&optional (n *bodies*))
  "Fill a fresh world with N bodies in +RINGS+ rings, and the sun at the middle.

ROUNDED HERE AS WELL AS BY THE KNOB, because this takes an argument and a REPL
is welcome to hand it anything. DOTIMES over a float is not an error this file
should be able to make: it threw after the sun and before the bodies, and what
you saw was one body and no complaint anywhere near it.

A FRESH WORLD AND NOT A RESET, because the count is a knob and the honest way to
change it at a REPL is to build the thing the new count describes. The sun is
the first entity and has the same three components as everything else -- what
makes it the sun is a radius of zero and a size the menu can turn."
  (setf world:*world* (world:make-world))
  (ensure-orbit-store)
  (ensure-place-store)
  (ensure-look-store)
  (let ((sun (world:spawn)))
    (add-orbit sun :radius 0.0 :speed 0.0 :phase 0.0 :lean 0.0)
    (add-place sun :x 0.0 :y 0.0 :z 0.0 :size *sun*)
    (add-look sun :r 1.0 :g 0.86 :b 0.42 :warm 1.0))
  (dotimes (i (max 0 (round n)))
    (let* ((ring (mod i +rings+))
           (radius (+ (%ring-radius ring) (random 0.5)))
           (e (world:spawn)))
      (add-orbit e :radius radius
                   :speed (/ 1.7 (max 0.9 (* radius 0.42)))
                   :phase (random s:+tau+)
                   :ring ring
                   :lean (* *tilt* (- (/ (float ring 1.0) +rings+) 0.4)))
      (add-place e :x radius :y 0.0 :z 0.0
                   :size (+ 0.16 (* 0.05 (mod i 3))))
      (add-look e :r (+ 0.45 (* 0.10 (mod i 4)))
                  :g (+ 0.62 (* 0.08 (mod i 3)))
                  :b (+ 0.80 (* 0.06 (mod i 5)))
                  :warm 0.0)))
  (body-count))

(defun body-count ()
  (rows-of 'place))

(defun %crossed-p (was now)
  "Whether a body passed the near side of its orbit between two angles.

The near side and not any side, so a chime lines up with something the eye can
see happening. Compared on the wrapped angle rather than on a position, because
a position crosses back and forth whenever the arithmetic jitters and an angle
that has gone past a mark has gone past it."
  (and (> was now) (< now 1.0) (> was 5.2)))

(defun advance (seconds)
  "Move every body along its orbit, and answer which ones passed the mark.

THE OUTERMOST RING AND NOT ALL FIVE. Every body crossing chimes about six times
a second at this count, which is a fault rather than an ornament; the outer ring
is slowest and fewest and comes to about one. The rows come back rather than a
count, because a row is what the throttle counts apart and a count is not: two
bodies crossing on the same tick are two sounds, and one body crossing twice
inside the interval is one, and neither of those is expressible in a number.

WHOLE COLUMNS AND NOT ONE ENTITY AT A TIME. There is no per-entity work here
worth the sparse lookup: every body has all three components, so the dense row
is the whole address, which is the case LGE2/ECS/ITERATE:WITH-COLUMNS exists
for."
  (let ((crossed '())
        (outer (float (1- +rings+) 1.0))
        (step (float (* seconds *rate*) 1.0)))
    (declare (type single-float step))
    (with-columns ((radius orbit radius) (speed orbit speed)
                   (phase orbit phase) (lean orbit lean) (ring orbit ring)
                   (px place x) (py place y) (pz place z))
      (dotimes (i (rows-of 'orbit) crossed)
        (let* ((was (aref phase i))
               (now (mod (+ was (* step (aref speed i))) s:+tau+))
               (r (aref radius i)))
          (setf (aref phase i) now
                (aref px i) (* r (s:cos* now))
                (aref py i) (* r (aref lean i) (s:sin* now))
                (aref pz i) (* r (s:sin* now)))
          (when (and (plusp r)
                     (= (aref ring i) outer)
                     (%crossed-p was now))
            (push i crossed)))))))

(sys:defphase :orbits)

(sys:defsystem orrery-system (:phase :orbits
                              :reads (orbit)
                              :writes (place))
  (advance dt))

;;; Shaders. Every one of them is a mixin an entity is composed of, which is
;;; what makes REFLOW below one call and not a file of string concatenation.

(shader:define-shader-entity lit () ())

(shader:define-class-shader (lit :fragment 10)
  "vec3 lit(vec3 colour, vec3 normal, float warm) {"
  "  vec3 n = normalize(normal);"
  "  vec3 sun = normalize(vec3(0.0, 0.35, 1.0));"
  "  float key = max(dot(n, sun), 0.0);"
  "  float rim = pow(1.0 - max(dot(n, vec3(0.0, 0.0, 1.0)), 0.0), 2.0);"
  "  vec3 shaded = colour * (0.20 + 0.85 * key) + vec3(0.25, 0.30, 0.45) * rim;"
  "  return mix(shaded, colour * 1.35, warm);"
  "}")

(shader:define-shader-entity body (lit) ())

(shader:define-class-shader (body :vertex)
  "layout(location = 0) in vec3 a_pos;"
  "layout(location = 1) in vec3 a_normal;"
  "layout(location = 2) in vec3 i_at;"
  "layout(location = 3) in vec3 i_tint;"
  "layout(location = 4) in float i_size;"
  "layout(location = 5) in float i_warm;"
  "uniform mat4 u_projection;"
  "uniform mat4 u_camera;"
  "out vec3 v_normal;"
  "out vec3 v_tint;"
  "out float v_warm;"
  "void main() {"
  "  v_normal = a_normal;"
  "  v_tint = i_tint;"
  "  v_warm = i_warm;"
  "  gl_Position = u_projection * u_camera"
  "              * vec4(a_pos * i_size + i_at, 1.0);"
  "}")

(shader:define-class-shader (body :fragment 100)
  "in vec3 v_normal;"
  "in vec3 v_tint;"
  "in float v_warm;"
  "out vec4 frag;"
  "void main() {"
  "  frag = vec4(lit(v_tint, v_normal, v_warm), 1.0);"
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
  "  frag = vec4(colour * (1.0 - 0.9 * dot(off, off)), 1.0);"
  "}")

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
  "  float cover = texture(u_font, v_uv).r;"
  "  if (cover < 0.35) discard;"
  "  frag = vec4(v_tint.rgb, v_tint.a * cover);"
  "}")

(shader:define-shader-entity panel () ())

(shader:define-class-shader (panel :vertex)
  "layout(location = 0) in vec2 a_corner;"
  "layout(location = 1) in vec4 i_rect;"
  "layout(location = 2) in vec4 i_tint;"
  "uniform vec2 u_resolution;"
  "out vec4 v_tint;"
  "void main() {"
  "  vec2 at = i_rect.xy + a_corner * i_rect.zw;"
  "  v_tint = i_tint;"
  "  vec2 ndc = vec2(at.x / u_resolution.x * 2.0 - 1.0,"
  "                  1.0 - at.y / u_resolution.y * 2.0);"
  "  gl_Position = vec4(ndc, 0.0, 1.0);"
  "}")

(shader:define-class-shader (panel :fragment)
  "in vec4 v_tint;"
  "out vec4 frag;"
  "void main() { frag = v_tint; }")

(shader:define-shader-entity label () ())

(shader:define-class-shader (label :vertex)
  "layout(location = 0) in vec2 a_corner;"
  "layout(location = 1) in vec4 i_rect;"
  "layout(location = 2) in vec4 i_uv;"
  "layout(location = 3) in vec4 i_tint;"
  "uniform mat4 u_projection;"
  "uniform mat4 u_camera;"
  "out vec2 v_uv;"
  "out vec4 v_tint;"
  "void main() {"
  "  vec2 at = i_rect.xy + a_corner * i_rect.zw;"
  "  v_uv = mix(i_uv.xy, i_uv.zw, a_corner);"
  "  v_tint = i_tint;"
  "  vec3 right = vec3(u_camera[0][0], u_camera[1][0], u_camera[2][0]);"
  "  vec3 up = vec3(u_camera[0][1], u_camera[1][1], u_camera[2][1]);"
  "  vec3 world = vec3(0.0, 2.05, 0.0) + right * at.x - up * at.y;"
  "  gl_Position = u_projection * u_camera * vec4(world, 1.0);"
  "}")

(shader:define-class-shader (label :fragment)
  "uniform sampler2D u_font;"
  "in vec2 v_uv;"
  "in vec4 v_tint;"
  "out vec4 frag;"
  "void main() {"
  "  float cover = texture(u_font, v_uv).r;"
  "  if (cover < 0.35) discard;"
  "  frag = vec4(v_tint.rgb, v_tint.a * cover);"
  "}")

(defun declare-programs ()
  (shader:entity-program 'body :uniforms (list "u_projection" "u_camera"))
  (shader:entity-program 'present :uniforms (list "u_offscreen"))
  (shader:entity-program 'panel :uniforms (list "u_resolution"))
  (shader:entity-program 'hud :uniforms (list "u_resolution" "u_font"))
  (shader:entity-program 'label
                         :uniforms (list "u_projection" "u_camera" "u_font")))

(defun reshade ()
  "Re-declare the programs after editing a mixin above.

The registry says a program moved, the engine sends the shaders frame and the
graph with it, and the browser relinks. Nothing reconnects and nothing here
touches a socket."
  (declare-programs)
  (values))

;;; The graph. A layout is the only description of a vertex row that exists,
;;; and the obj reader below packs against this one.

(defun declare-graph ()
  (uidraw:declare-ui)
  (layout:deflayout "body"
    (pos 3 :f32)
    (normal 3 :f32))
  (layout:deflayout "body-rows"
    (at 3 :f32)
    (tint 3 :f32)
    (size 1 :f32)
    (warm 1 :f32))
  (target:deftarget "screen" :width *canvas-wide* :height *canvas-high*)
  (target:deftarget "offscreen"
    :width *wide* :height *high* :colour :rgba8 :depth t)
  (pass:defpass "world"
    :program "body" :target "offscreen" :priority 10 :kind :draws
    :clear (list 0.04 0.05 0.09 1.0) :clear-mask (list :colour :depth)
    :depth-test t :depth-func :lequal :depth-write t
    :cull :back :winding :ccw :blend nil)
  (pass:defpass "label"
    :program "label" :target "offscreen" :priority 14 :kind :draws
    :depth-test t :depth-func :lequal :depth-write nil
    :cull nil :blend :alpha
    :textures (list (cons font:+built-in-texture+ "u_font")))
  (pass:defpass "ui-panel"
    :program "panel" :target "offscreen" :priority 16 :kind :draws
    :depth-test nil :depth-write nil :cull nil :blend :alpha)
  (pass:defpass "hud"
    :program "hud" :target "offscreen" :priority 18 :kind :draws
    :depth-test nil :depth-write nil :cull nil :blend :alpha
    :textures (list (cons font:+built-in-texture+ "u_font")))
  (pass:defpass "ui-text"
    :program "hud" :target "offscreen" :priority 19 :kind :draws
    :depth-test nil :depth-write nil :cull nil :blend :alpha
    :textures (list (cons font:+built-in-texture+ "u_font")))
  (pass:defpass "present"
    :program "present" :target "screen" :priority 20 :kind :fullscreen
    :clear (list 0.0 0.0 0.0 1.0) :clear-mask (list :colour)
    :depth-test nil :depth-write nil :cull nil :blend nil))

(defun declare-mesh ()
  "The octahedron beside this file, read under the layout above.

THE ONE MESH IN THIS TREE THAT WAS NOT GENERATED. OBJ:OBJ-MESH derives the
vertex count, the index count and the bounding box from the file, and refuses a
layout with a field a Wavefront file cannot fill -- which is the whole reason
the layout is named here rather than assumed. Everything the picture shows is
this one mesh: the sun is an instance of it and so is every body."
  (obj:obj-mesh (merge-pathnames "body.obj"
                                 (asdf:system-source-directory :orrery))
                :layout "body" :name "body"))

;;; The sound. Generated, because horror-lge generates everything it plays and
;;; an engine that can only play a file somebody exported is wrong for it.

(defparameter +sample-rate+ 22050)

(defun %u16 (out n)
  (vector-push-extend (ldb (byte 8 0) n) out)
  (vector-push-extend (ldb (byte 8 8) n) out))

(defun %u32 (out n)
  (dotimes (i 4) (vector-push-extend (ldb (byte 8 (* i 8)) n) out)))

(defun %ascii (out text)
  (loop :for c :across text :do (vector-push-extend (char-code c) out)))

(defun wav-octets (hz seconds &key (rate +sample-rate+))
  "A chime at HZ for SECONDS, as a mono sixteen-bit PCM WAV.

ARITHMETIC AND NOT A FILE. There is no audio anywhere on this disk and there is
a sound in this example, which is the point being made: a clip is octets, and
where they came from is the game's business. A fifth above the fundamental and
an exponential decay is enough to be recognisable as a note rather than a beep,
which matters only because a beep in a demo reads as a mistake.

The header is written out rather than reached for because a WAV header is
forty-four bytes and a dependency is a dependency. decodeAudioData reads this in
every browser that runs WebGL2."
  (let* ((frames (round (* rate seconds)))
         (bytes (* 2 frames))
         (out (make-array (+ 44 bytes) :element-type '(unsigned-byte 8)
                                       :adjustable t :fill-pointer 0)))
    (%ascii out "RIFF")
    (%u32 out (+ 36 bytes))
    (%ascii out "WAVE")
    (%ascii out "fmt ")
    (%u32 out 16)
    (%u16 out 1)
    (%u16 out 1)
    (%u32 out rate)
    (%u32 out (* rate 2))
    (%u16 out 2)
    (%u16 out 16)
    (%ascii out "data")
    (%u32 out bytes)
    (dotimes (i frames)
      (let* ((at (/ (float i 1.0) rate))
             (fade (exp (* -7.0 (/ at seconds))))
             (wave (+ (* 0.62 (s:sin* (* s:+tau+ hz at)))
                      (* 0.28 (s:sin* (* s:+tau+ hz 1.5 at)))))
             (level (round (* 26000 fade wave))))
        (%u16 out (ldb (byte 16 0) level))))
    (coerce out '(simple-array (unsigned-byte 8) (*)))))

(defun declare-sound ()
  "One chime, three takes, over HTTP.

THREE CLIPS AND NOT ONE, because a sound repeated identically is the thing that
makes a demo grating, and picking among takes is the client's job -- it holds
the list and chooses. The interval is per source and the source below is the
body that crossed, so a dozen bodies crossing together are a dozen chimes and
one body crossing twice inside the interval is one.

They go over HTTP because they are over LGE2/GL/BULK:*LIMIT*, and that is the
only reason: a sound is a URL to a browser whatever its size, and the engine
decides which side of the limit it is on without this file saying."
  (sound:defsound "chime"
    :clips (list (wav-octets 523.25 0.55)
                 (wav-octets 659.25 0.55)
                 (wav-octets 783.99 0.45))
    :gain 0.35 :interval 90.0 :mime "audio/wav"))

(defun chime (&key source)
  "Ask every browser to play the chime once."
  (when (and *sounding* sock:*server*)
    (incf *chimes*)
    (sock:broadcast (sound:play-frame "chime" :source source))))

;;; Lettering. The HUD is in the target's own pixels at one unit to the texel,
;;; and the label stands in the world over the sun.

(defparameter *hud-at* '(12 46)
  "Where the HUD starts, in the offscreen target's pixels.

FORTY-SIX DOWN AND NOT TEN, and the reason is the screenshot harness rather than
taste: it centres a 720 tall canvas in a viewport about a hundred and forty
pixels shorter and crops both ends, so the top thirty-five pixels of THIS target
-- which the present pass magnifies by two -- are cut off a shot while being
perfectly visible in a browser. A caption nobody can screenshot is a caption
that gets called missing, and it took one to work that out.")
(defparameter *hud-column* 400)
(defparameter *label* "the sun is the same mesh")
(defparameter *label-size* 0.5)

(defun hud-text ()
  "What the picture says about itself, wrapped by the engine drawing it."
  (format nil "LGE2 ORRERY   t=~,1f  bodies=~d  chimes=~d~%~{~a~^~%~}"
          *clock* (body-count) *chimes*
          (font:wrap (font:named font:+built-in+)
                     (concatenate 'string
                                  "one ecs, one mesh read off disk, one draw "
                                  "call, a generated wav over http, and a menu "
                                  "the server laid out and hit-tested")
                     *hud-column*)))

(defun hud-draws-frame ()
  (multiple-value-bind (data count which)
      (text:text-rows (font:named font:+built-in+) (hud-text)
                      :at *hud-at* :colour (list 0.94 0.96 1.0 1.0))
    (view:draws :pass "hud" :mesh text:+quad-mesh+ :instances count
                :layout which :data data)))

(defun label-draws-frame ()
  "The label, centred on the sun by measuring it rather than by guessing."
  (let ((f (font:named font:+built-in+)))
    (multiple-value-bind (wide high) (font:measure f *label* :size *label-size*)
      (declare (ignore high))
      (multiple-value-bind (data count which)
          (text:text-rows f *label* :size *label-size*
                          :at (list (* -0.5 wide) 0.0)
                          :colour (list 1.0 0.86 0.42 1.0))
        (view:draws :pass "label" :mesh text:+quad-mesh+ :instances count
                    :layout which :data data)))))

;;; The menu. Data, laid out and hit-tested where the metrics already are.

(defvar *last-press* '()
  "What the last press found, as (message argument id). Here so a harness can
assert that a real click in a real browser reached this image.")

(defparameter *menu-wide* 176)

(defun %button (arg text)
  (wid:box :id arg :on "menu" :arg arg :pad 3
           :align :center :justify :center
           :bg (list 0.14 0.19 0.31 0.95)
           :children (list (wid:label :text text
                                      :fg (list 0.92 0.95 1.0 1.0)))))

(defun hud-depth ()
  "How far down the HUD reaches, measured. The menu sits under it and moves when
the wrap does, which is a thing only the side holding the metrics can do."
  (multiple-value-bind (wide high)
      (font:measure (font:named font:+built-in+) (hud-text))
    (declare (ignore wide))
    (+ (second *hud-at*) (ceiling high) 6)))

(defun menu-tree ()
  "The menu as data. The outer box covers the picture so the panel can be placed
against a corner of it, and declines the pointer so that a press anywhere else
answers nothing rather than answering the layer."
  (wid:box :id "layer" :w :grow :h :grow :dir :column
           :justify :start :align :start :pad 8
           :pointer :none :on "menu" :arg "layer"
           :children
           (list
            (wid:box :id "under-the-hud" :w :grow :h (hud-depth))
            (wid:box :id "menu" :dir :column :gap 4 :pad 6 :w *menu-wide*
                     :bg (list 0.05 0.06 0.11 1.0)
                     :children
                     (list (wid:label :id "title" :text "ORRERY"
                                      :fg (list 1.0 0.86 0.42 1.0))
                           (wid:box :id "buttons" :dir :row :gap 4
                                    :children
                                    (list (%button "run"
                                                   (if (plusp *rate*)
                                                       "RUNNING" "STOPPED"))
                                          (%button "sound"
                                                   (if *sounding*
                                                       "SOUND ON" "SOUND OFF"))))
                           (wid:box :id "counts" :dir :row :gap 4
                                    :children
                                    (list (%button "fewer" "FEWER")
                                          (%button "more" "MORE"))))))))

(defun declare-menu ()
  (ui:screen "menu"
             :tree (menu-tree)
             :font (font:named font:+built-in+)
             :width *wide* :height *high*))

(defun pressed-at (x y)
  "What the menu found under a press given in CANVAS pixels. This game declared
both the target and the pass that magnifies it, so the ratio is its to know."
  (ui:pressed (* x (/ (float *wide* 1.0) *canvas-wide*))
              (* y (/ (float *high* 1.0) *canvas-high*))))

(defun %pressed (arg)
  "What a button does. Every one of them is visible in a still picture, which is
the only reason these four and not four others."
  (cond ((string= arg "run")
         (knob:knob :rate (if (plusp *rate*) 0.0 1.0)))
        ((string= arg "sound")
         (setf *sounding* (not *sounding*))
         (when *sounding* (chime :source "menu")))
        ((string= arg "more")
         (knob:knob :bodies (min 512 (* 2 (max 4 *bodies*)))))
        ((string= arg "fewer")
         (knob:knob :bodies (max 4 (floor *bodies* 2)))))
  (declare-menu))

;;; Keys. Nothing below this function names an event.code.

(defparameter *step* 0.35)

(defun declare-keys ()
  (keymap:defkeymap "wasd"
    ("KeyA" :left) ("ArrowLeft" :left)
    ("KeyD" :right) ("ArrowRight" :right)
    ("KeyW" :closer) ("ArrowUp" :closer)
    ("KeyS" :further) ("ArrowDown" :further)
    ("KeyQ" :higher) ("KeyE" :lower)
    ("Space" :run) ("KeyM" :sound))
  (keymap:defkeymap "esdf"
    ("KeyS" :left) ("ArrowLeft" :left)
    ("KeyF" :right) ("ArrowRight" :right)
    ("KeyE" :closer) ("ArrowUp" :closer)
    ("KeyD" :further) ("ArrowDown" :further)
    ("KeyW" :higher) ("KeyR" :lower)
    ("Space" :run) ("KeyM" :sound))
  (keymap:use "wasd"))

(defun fly-by (name)
  "Make the map called NAME the live one. A browser already watching is rebound
by the resend and never hears about it."
  (keymap:use name))

(defun fly (action)
  "Do whatever ACTION says, or nothing for an action nobody declared."
  (case action
    (:left (decf *spin* *step*))
    (:right (incf *spin* *step*))
    (:closer (knob:knob :distance (max 4.0 (- *distance* 1.0))))
    (:further (knob:knob :distance (min 40.0 (+ *distance* 1.0))))
    (:higher (knob:knob :eye-height (+ *eye-height* 0.6)))
    (:lower (knob:knob :eye-height (- *eye-height* 0.6)))
    (:run (%pressed "run"))
    (:sound (%pressed "sound")))
  action)

;;; What goes on the wire: a view, the instance rows, and the lettering.

(defun %f32 (out x)
  (let ((bits (blob:single-bits (float x 1.0))))
    (dotimes (i 4)
      (vector-push-extend (ldb (byte 8 (* i 8)) bits) out))))

(defun rows-bytes ()
  "Every body as an instance row, read straight out of the component columns.

THIS FUNCTION IS THE WHOLE BOUNDARY BETWEEN THE SIMULATION AND THE RENDERER. On
one side is component storage the engine has never heard of; on the other is a
blob under a declared layout. Nothing in src/ knows what an orbit is, and this
file never says how wide a row is -- the layout does, on both sides of the
wire."
  (let ((out (make-array 0 :element-type '(unsigned-byte 8)
                           :adjustable t :fill-pointer 0)))
    (with-columns ((px place x) (py place y) (pz place z) (size place size)
                   (r look r) (g look g) (b look b) (warm look warm))
      (dotimes (i (rows-of 'place))
        (%f32 out (aref px i))
        (%f32 out (aref py i))
        (%f32 out (aref pz i))
        (%f32 out (aref r i))
        (%f32 out (aref g i))
        (%f32 out (aref b i))
        (%f32 out (if (zerop i) *sun* (aref size i)))
        (%f32 out (aref warm i))))
    (coerce out '(simple-array (unsigned-byte 8) (*)))))

(defun draws-frame ()
  (view:draws :pass "world" :mesh "body" :instances (body-count)
              :layout "body-rows" :data (rows-bytes)))

(defun view-frame ()
  "A camera orbiting the middle, against the TARGET's aspect and not the
canvas's: the world pass draws into 640 by 360, and a projection built from the
window would stretch by whatever the window happened to be."
  (let* ((angle (+ (* *clock* *orbit*) *spin*))
         (eye (m:v3 (* *distance* (s:sin* angle))
                    *eye-height*
                    (* *distance* (s:cos* angle))))
         (camera (m:m4look-at eye (m:v3 0.0 0.0 0.0) (m:v3 0.0 1.0 0.0)))
         (projection (m:m4perspective (s:deg 48.0)
                                      (/ (float *wide* 1.0) (float *high* 1.0))
                                      0.1 200.0)))
    (view:view :projection projection :camera camera :eye eye)))

(defun frames ()
  "Everything this game draws, each under the key that names it on the client.

One list for the greeting and for the tick, so that a client which has just
arrived and one that has been here a minute are holding the same frames under
the same keys and the tick behind a greeting sends nothing."
  (list (cons (view:draws-key "world" "body") (draws-frame))
        (cons (view:draws-key "label" text:+quad-mesh+) (label-draws-frame))
        (cons (view:draws-key "hud" text:+quad-mesh+) (hud-draws-frame))
        (cons view:+view-key+ (view-frame))))

(defclass orrery (game:game) ()
  (:default-initargs :name "orrery" :rate 30)
  (:documentation "The whole engine in one picture. Everything it has to say is
above and none of it is lifecycle."))

(defmethod game:setup ((g orrery))
  "Declare everything, in the order the checks demand rather than the order the
picture is built in. THE FONT COMES BEFORE THE GRAPH because a pass may only
bind a texture that is declared, and the label and HUD passes bind the atlas --
declared after them, DEFPASS refuses by name, which is the check doing its job
at the moment it can still say something useful."

  (declare-keys)
  (declare-programs)
  (font:built-in)
  (declare-graph)
  (declare-mesh)
  (declare-sound)
  (populate)
  (declare-menu)
  (setf *clock* 0.0 *spin* 0.0 *chimes* 0))

(defmethod game:greet ((g orrery) id)
  "The engine's declarations, then this game's first frame of state.

CALL-NEXT-METHOD sends the keymap, the sounds, the programs, the graph, the mesh
and the menu in the order a client can take them, which is the engine's to know.
What is left is what only this game has: where it is seen from and what it is
drawing. The mouse is left to the menu, because this page has buttons on it."
  (call-next-method)
  (sock:send-to id (view:grab :lock nil))
  (dolist (pair (frames))
    (sock:send-to id (cdr pair) :key (car pair))))

(defmethod game:tick ((g orrery) seconds)
  "Advance the world, chime for whatever passed the mark, and offer the frames.

OFFER AND NOT SEND: each frame is built every tick because building it is how
this game finds out whether it changed, and each carries the key of the slot it
lands in. The rows move every tick and go every tick; the HUD moves when its
numbers do; the label never moves at all and is sent once."
  (incf *clock* seconds)
  (dolist (row (advance seconds))
    (chime :source (format nil "body-~d" row)))
  (dolist (pair (frames))
    (sock:broadcast (cdr pair) :key (car pair))))

(defmethod game:act ((g orrery) id what)
  "A look turns the camera, a press is offered to the menu, and a key does
whatever it was bound to."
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
             (when (equal "menu" on) (%pressed arg))))
          (t (fly (keymap:action (scene:act-action what)))))))
