(in-package #:flock)

(defvar *pending* (d:box '()))

(knob:defknob :perception *perception*)
(knob:defknob :separation *separation*)
(knob:defknob :max-speed *max-speed*)
(knob:defknob :min-speed *min-speed*)
(knob:defknob :sep-weight *sep-weight*)
(knob:defknob :ali-weight *ali-weight*)
(knob:defknob :coh-weight *coh-weight*)
(knob:defknob :size *size*)

(shader:define-shader-entity screen () ())

(shader:define-class-shader (screen :vertex)
  "layout(location = 0) in vec2 a_pos;"
  "layout(location = 1) in vec3 a_color;"
  "uniform vec2 u_resolution;"
  "out vec3 v_color;"
  "void main() {"
  "  vec2 clip = (a_pos / u_resolution) * 2.0 - 1.0;"
  "  gl_Position = vec4(clip.x, -clip.y, 0.0, 1.0);"
  "  v_color = a_color;"
  "}")

(shader:define-shader-entity tinted () ())

(shader:define-class-shader (tinted :fragment 10)
  "vec3 tint(vec3 c) { return c; }")

(shader:define-shader-entity boid (screen tinted) ())

(shader:define-class-shader (boid :fragment 100)
  "in vec3 v_color;"
  "out vec4 frag;"
  "void main() { frag = vec4(tint(v_color), 0.92); }")

(defun declare-program ()
  (shader:entity-program 'boid
                         :uniforms (list "u_resolution")
                         :attributes (list "a_pos" "a_color")))

(defun spill (n)
  "Make the flock N boids. Call it while it runs."
  (setf boids:*width* (float *width* 1.0)
        boids:*height* (float *height* 1.0))
  (boids:build n)
  (setf *count* n))

(defun tints ()
  "One packed colour a boid, as 0xRRGGBB. Three bytes where three floats were."
  (let ((out (make-array *count* :element-type '(unsigned-byte 32))))
    (lge2/ecs/iterate:with-columns ((vx boids:velocity dx) (vy boids:velocity dy))
      (dotimes (i *count* out)
        (let ((angle (s:atan2* (aref vy i) (aref vx i))))
          (multiple-value-bind (r g b) (%hue angle)
            (setf (aref out i)
                  (logior (ash (min 255 (max 0 (round (* 255.0 r)))) 16)
                          (ash (min 255 (max 0 (round (* 255.0 g)))) 8)
                          (min 255 (max 0 (round (* 255.0 b))))))))))))

(defun scene-frame ()
  (scene:scene :packed (packed) :tint (tints) :count *count* :time *clock*))

(defun config-frame ()
  (scene:config :width *width* :height *height*
                :clear *clear* :program "boid" :shape "dart"))

(defun %take-pending ()
  (let ((taken '()))
    (d:swap! *pending* (lambda (all) (setf taken all) '()))
    (reverse taken)))

(defun %apply (act)
  (let ((name (first act)))
    (cond ((string= name "Space") (spill *count*))
          ((string= name "KeyR") (spill *count*))
          ((string= name "pointer")
           (let ((n (min 8000 (round (* 1.5 (max 8 *count*))))))
             (spill n)))
          (t nil))))

(defclass flock (game:game)
  ((count :initarg :count :reader how-many :initform 1200))
  (:default-initargs :name "flock" :rate 60)
  (:documentation "A flock of boids. COUNT is how many it starts with; SPILL
changes it while it runs."))

(defmethod game:setup ((g flock))
  (declare-program)
  (setf *clock* 0.0 *tick* 0)
  (spill (how-many g)))

(defmethod game:declared ((g flock))
  "The engine's declarations, then how big the world is.

CONFIG is the sprite path's frame and this game means every field of it: the
canvas size, the clear colour, the program to draw with and the shape to draw.
A game with a render graph declares those four things four other ways and sends
no CONFIG at all."
  (append (call-next-method)
          (list (cons scene:+config-key+ (config-frame)))))

(defmethod game:greet ((g flock) id)
  (call-next-method)
  (sock:send-to id (scene-frame)))

(defmethod game:act ((g flock) id what)
  "A key or a click, held until the tick drains it.

Sockets deliver on their own threads and the tick owns the boid arrays, so
nothing here touches them. It is the smallest version of the rule that lets a
bigger world tick its regions in parallel."
  (declare (ignore id))
  (when (and (string= "act" (frame:frame-type what)) (scene:act-down what))
    (d:swap! *pending*
             (lambda (all) (cons (list (scene:act-name what)) all)))))

(defmethod game:tick ((g flock) seconds)
  (let ((seconds (min seconds 0.05)))
    (dolist (act (%take-pending)) (%apply act))
    (incf *clock* seconds)
    (incf *tick*)
    (boids:tick seconds)
    (when (zerop (mod *tick* *send-every*))
      (sock:broadcast (scene-frame)))))

(defun reshade ()
  "Re-declare the program, for when the GLSL source strings themselves moved.

A shader CLASS edit needs nothing: it re-derives every class under it and
re-declares the program by itself. This is for *VERTEX* and *FRAGMENT*, which are
strings the program is built from and not part of any class."
  (declare-program))
