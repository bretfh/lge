(in-package #:bounce)

(defun scene-frame ()
  (lisp-graphics/wire/scene:scene :packed (packed) :tint (tints)
               :count (fill-pointer *bodies*) :time *clock*))

(defun config-frame ()
  (lisp-graphics/wire/scene:config :width *width* :height *height*
                :clear *clear* :program "body" :shape "quad"))

(defmethod game:declared ((g bounce))
  "The engine's declarations, and then how big the canvas is.

CONFIG belongs to the sprite path and carries the canvas size, which is the one
thing in it a game still has to say."
  (append (call-next-method)
          (list (cons lisp-graphics/wire/scene:+config-key+ (config-frame)))))

(defmethod game:greet ((g bounce) id)
  (call-next-method)
  (lisp-graphics/serve/socket:send-to id (scene-frame)))

(defmethod game:act ((g bounce) id what)
  "A key or a click, held until the tick drains it.

Sockets deliver on their own threads and the tick owns the body vector, so
nothing here touches it."
  (declare (ignore id))
  (when (and (string= "act" (frame:frame-type what)) (lisp-graphics/wire/scene:act-down what))
    (d:swap! *pending*
             (lambda (all)
               (cons (list (lisp-graphics/wire/scene:act-name what) (lisp-graphics/wire/scene:act-x what)
                           (lisp-graphics/wire/scene:act-y what))
                     all)))))

(defmethod game:tick :after ((g bounce) seconds)
  (declare (ignore seconds))
  (unless (typep (core:context g) 'app:context)
    (lisp-graphics/serve/socket:broadcast (scene-frame))))
