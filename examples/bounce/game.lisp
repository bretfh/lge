(in-package #:bounce)

(defvar *pending* (d:box '())
  "What arrived from a socket since the last tick.

Sockets deliver on their own threads and the tick owns the body vector, so
nothing writes to that vector except the tick. Anything else asks here, and the
tick drains it. It is the smallest version of the rule that lets a bigger world
tick its regions in parallel.")

(defclass bounce (game:game)
  ((count :initarg :count :reader how-many :initform 24))
  (:default-initargs :name "bounce" :rate 60)
  (:documentation "A world of bouncing bodies. COUNT is how many it starts with;
SPILL changes it while it runs."))

(defparameter *vertex* "
layout(location = 0) in vec2 a_pos;
layout(location = 1) in vec3 a_color;
uniform vec2 u_resolution;
out vec3 v_color;
void main() {
  vec2 clip = (a_pos / u_resolution) * 2.0 - 1.0;
  gl_Position = vec4(clip.x, -clip.y, 0.0, 1.0);
  v_color = a_color;
}
")

(defparameter *fragment* "
in vec3 v_color;
uniform float u_time;
out vec4 frag;
void main() {
  frag = vec4(v_color * (0.80 + 0.20 * sin(u_time * 3.0)), 1.0);
}
")

(defun declare-program ()
  (program:defprogram "body"
    :vertex *vertex*
    :fragment *fragment*
    :uniforms '("u_resolution" "u_time")
    :attributes '("a_pos" "a_color")))

(defun scene-frame ()
  (scene:scene :packed (packed) :tint (tints)
               :count (fill-pointer *bodies*) :time *clock*))

(defun config-frame ()
  (scene:config :width *width* :height *height*
                :clear *clear* :program "body" :shape "quad"))

(defun %take-pending ()
  (let ((taken '()))
    (d:swap! *pending* (lambda (all) (setf taken all) '()))
    (reverse taken)))

(defmethod game:setup ((g bounce))
  (declare-program)
  (setf *clock* 0.0)
  (spill (how-many g)))

(defmethod game:declared ((g bounce))
  "The engine's declarations, and then how big the canvas is.

CONFIG belongs to the sprite path and carries the canvas size, which is the one
thing in it a game still has to say."
  (append (call-next-method)
          (list (cons scene:+config-key+ (config-frame)))))

(defmethod game:greet ((g bounce) id)
  (call-next-method)
  (sock:send-to id (scene-frame)))

(defmethod game:act ((g bounce) id what)
  "A key or a click, held until the tick drains it.

Sockets deliver on their own threads and the tick owns the body vector, so
nothing here touches it."
  (declare (ignore id))
  (when (and (string= "act" (frame:frame-type what)) (scene:act-down what))
    (d:swap! *pending*
             (lambda (all)
               (cons (list (scene:act-name what) (scene:act-x what)
                           (scene:act-y what))
                     all)))))

(defmethod game:tick ((g bounce) seconds)
  (let ((seconds (min seconds 0.1)))
    (dolist (act (%take-pending)) (%apply act))
    (advance seconds)
    (sock:broadcast (scene-frame))))

(defun reshade ()
  "Re-declare the program.

That is the whole of it now. DEFPROGRAM tells the registry, the engine is
listening, and the browser has the new shader before you have let go of the key.
This used to broadcast by hand, and every game had its own copy of it."
  (declare-program))
