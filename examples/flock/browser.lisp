(in-package #:flock)

(defun scene-frame ()
  (lisp-graphics/wire/scene:scene :packed (packed) :tint (tints) :count *count* :time *clock*))

(defun config-frame ()
  (lisp-graphics/wire/scene:config :width *width* :height *height*
                :clear *clear* :program "boid" :shape "dart"))

(defmethod game:declared ((g flock))
  "The engine's declarations, then how big the world is.

CONFIG is the sprite path's frame and this game means every field of it: the
canvas size, the clear colour, the program to draw with and the shape to draw.
A game with a render graph declares those four things four other ways and sends
no CONFIG at all."
  (append (call-next-method)
          (list (cons lisp-graphics/wire/scene:+config-key+ (config-frame)))))

(defmethod game:greet ((g flock) id)
  (call-next-method)
  (lisp-graphics/serve/socket:send-to id (scene-frame)))

(defmethod game:act ((g flock) id what)
  "A key or a click, held until the tick drains it.

Sockets deliver on their own threads and the tick owns the boid arrays, so
nothing here touches them. It is the smallest version of the rule that lets a
bigger world tick its regions in parallel."
  (declare (ignore id))
  (when (and (string= "act" (frame:frame-type what)) (lisp-graphics/wire/scene:act-down what))
    (d:swap! *pending*
             (lambda (all) (cons (list (lisp-graphics/wire/scene:act-name what)) all)))))

(defmethod game:tick :after ((g flock) seconds)
  (declare (ignore seconds))
  (unless (typep (core:context g) 'app:context)
    (when (zerop (mod *tick* *send-every*)) (lisp-graphics/serve/socket:broadcast (scene-frame)))))
