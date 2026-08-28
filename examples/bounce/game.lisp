(defpackage #:bounce
  (:use #:cl)
  (:local-nicknames (#:d #:lge2/data)
                    (#:frame #:lge2/wire/frame)
                    (#:program #:lge2/gl/program)
                    (#:scene #:lge2/wire/scene)
                    (#:s #:lge2/shared/scalar)
                    (#:sock #:lge2/serve/socket)
                    (#:game #:lge2/game/protocol))
  (:documentation "A whole game, and it has no client code.

Everything the browser needs arrives as a frame: the shader that draws a body,
the size of the world, the colour behind it, and the bodies themselves. The
client that renders this is the engine's, unmodified, and knows nothing about
bouncing.

It is also the whole of what a game has to write. There is no START, no STOP, no
GREET and no tick registration here: those are the same in every game and the
engine has them. What is left is four methods and the bouncing.

Run it with (lge2/game/serve:start 'bounce:bounce :port 8080).

Try it while it runs. (bounce:gravity 0) and the bodies float; (bounce:spill 60)
and there are sixty of them; edit *FRAGMENT* and (bounce:reshade) and they are a
different colour before you have let go of the key -- and that last one is now
the registry resending rather than anything this file arranged. None of it is a
rebuild.")
  (:export #:bounce #:gravity #:spill #:reshade #:bodies #:how-many #:*gravity*
           #:*bounce* #:*width* #:*height* #:*vertex* #:*fragment*))
(in-package #:bounce)

(defparameter *width* 960)
(defparameter *height* 540)
(defparameter *rate* 60 "Ticks a second.")
(defparameter *gravity* 900.0 "Pixels a second a second.")
(defparameter *bounce* 0.82 "How much of its speed a body keeps off a wall.")
(defparameter *drag* 0.999)
(defparameter *clear* #(0.05 0.05 0.08))

(defvar *bodies* (make-array 0 :adjustable t :fill-pointer t))
(defvar *pending* (d:box '())
  "What arrived from a socket since the last tick.

Sockets deliver on their own threads and the tick owns the body vector, so
nothing writes to that vector except the tick. Anything else asks here, and the
tick drains it. It is the smallest version of the rule that lets a bigger world
tick its regions in parallel.")
(defvar *clock* 0.0)

(defclass bounce (game:game)
  ((count :initarg :count :reader how-many :initform 24))
  (:default-initargs :name "bounce" :rate 60)
  (:documentation "A world of bouncing bodies. COUNT is how many it starts with;
SPILL changes it while it runs."))

(defstruct (body (:constructor make-body (x y dx dy size spin r g b)))
  x y dx dy size spin (angle 0.0) r g b)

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

(defun spawn (&optional x y)
  (vector-push-extend
   (make-body (or x (+ 40.0 (random (- *width* 80.0))))
              (or y (+ 40.0 (random (- *height* 80.0))))
              (- (random 400.0) 200.0)
              (- (random 300.0) 150.0)
              (+ 8.0 (random 26.0))
              (- (random 6.0) 3.0)
              (+ 0.35 (random 0.65))
              (+ 0.25 (random 0.55))
              (+ 0.40 (random 0.60)))
   *bodies*)
  (fill-pointer *bodies*))

(defun spill (n)
  "Make the world hold N bodies. Call it from the REPL while it runs."
  (setf (fill-pointer *bodies*) 0)
  (dotimes (i n (fill-pointer *bodies*)) (spawn)))

(defun gravity (pixels)
  (setf *gravity* (float pixels 1.0)))

(defun bodies () *bodies*)

(defun %step (b seconds)
  (setf (body-dy b) (+ (body-dy b) (* *gravity* seconds))
        (body-dx b) (* (body-dx b) *drag*)
        (body-x b) (+ (body-x b) (* (body-dx b) seconds))
        (body-y b) (+ (body-y b) (* (body-dy b) seconds))
        (body-angle b) (+ (body-angle b) (* (body-spin b) seconds)))
  (let ((half (* 0.5 (body-size b))))
    (when (< (body-x b) half)
      (setf (body-x b) half (body-dx b) (* (- (body-dx b)) *bounce*)))
    (when (> (body-x b) (- *width* half))
      (setf (body-x b) (- *width* half) (body-dx b) (* (- (body-dx b)) *bounce*)))
    (when (< (body-y b) half)
      (setf (body-y b) half (body-dy b) (* (- (body-dy b)) *bounce*)))
    (when (> (body-y b) (- *height* half))
      (setf (body-y b) (- *height* half)
            (body-dy b) (* (- (body-dy b)) *bounce*)))))

(defun packed ()
  "Four sixteen-bit numbers a body: x, y, angle, size, quantised against the
world's own size."
  (let ((out (make-array (* 4 (fill-pointer *bodies*))
                         :element-type '(unsigned-byte 16)))
        (sx (/ 65535.0 (float *width* 1.0)))
        (sy (/ 65535.0 (float *height* 1.0))))
    (loop :for i :below (fill-pointer *bodies*)
          :for b := (aref *bodies* i)
          :for at := (* i 4)
          :do (setf (aref out at)
                    (min 65535 (max 0 (round (* (body-x b) sx))))
                    (aref out (+ at 1))
                    (min 65535 (max 0 (round (* (body-y b) sy))))
                    (aref out (+ at 2))
                    (logand (round (* (+ (body-angle b) s:+pi+)
                                      scene:+angle-scale+))
                            #xffff)
                    (aref out (+ at 3))
                    (min 65535 (max 0 (round (body-size b))))))
    out))

(defun tints ()
  "One packed colour a body, as 0xRRGGBB."
  (let ((out (make-array (fill-pointer *bodies*) :element-type '(unsigned-byte 32))))
    (loop :for i :below (fill-pointer *bodies*)
          :for b := (aref *bodies* i)
          :do (setf (aref out i)
                    (logior (ash (min 255 (max 0 (round (* 255.0 (body-r b))))) 16)
                            (ash (min 255 (max 0 (round (* 255.0 (body-g b))))) 8)
                            (min 255 (max 0 (round (* 255.0 (body-b b))))))))
    out))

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

(defun %apply (act)
  (let ((name (first act))
        (x (second act))
        (y (third act)))
    (cond ((string= name "Space") (setf *gravity* (if (zerop *gravity*) 900.0 0.0)))
          ((string= name "KeyR") (spill (fill-pointer *bodies*)))
          ((string= name "pointer") (spawn x y))
          (t nil))))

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
    (incf *clock* seconds)
    (loop :for i :below (fill-pointer *bodies*)
          :do (%step (aref *bodies* i) seconds))
    (sock:broadcast (scene-frame))))

(defun reshade ()
  "Re-declare the program.

That is the whole of it now. DEFPROGRAM tells the registry, the engine is
listening, and the browser has the new shader before you have let go of the key.
This used to broadcast by hand, and every game had its own copy of it."
  (declare-program))
