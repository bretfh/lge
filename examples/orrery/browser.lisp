(in-package #:orrery)

(defun hud-draws-frame ()
  (multiple-value-bind (data count layout) (hud-rows)
    (view:draws :pass "hud" :mesh text:+quad-mesh+ :instances count :layout layout :data data)))

(defun label-draws-frame ()
  (multiple-value-bind (data count layout) (label-rows)
    (view:draws :pass "label" :mesh text:+quad-mesh+ :instances count :layout layout :data data)))

(defun view-frame ()
  "A camera orbiting the middle, against the TARGET's aspect and not the
canvas's: the world pass draws into 640 by 360, and a projection built from the
window would stretch by whatever the window happened to be."
  (multiple-value-bind (camera projection eye) (view-matrices)
    (view:view :projection projection :camera camera :eye eye)))

(setf *play-chime*
      (lambda (source)
        (when lisp-graphics/serve/socket:*server*
          (incf *chimes*)
          (lisp-graphics/serve/socket:broadcast (sound:play-frame "chime" :source source)))))

(defun draws-frame ()
  (view:draws :pass "world" :mesh "body" :instances (body-count)
              :layout "body-rows" :data (rows-bytes)))

(defun frames ()
  "Everything this game draws, each under the key that names it on the client.

One list for the greeting and for the tick, so that a client which has just
arrived and one that has been here a minute are holding the same frames under
the same keys and the tick behind a greeting sends nothing."
  (list (cons (view:draws-key "world" "body") (draws-frame))
        (cons (view:draws-key "label" text:+quad-mesh+) (label-draws-frame))
        (cons (view:draws-key "hud" text:+quad-mesh+) (hud-draws-frame))
        (cons view:+view-key+ (view-frame))))

(defmethod game:greet ((g orrery) id)
  "The engine's declarations, then this game's first frame of state.

CALL-NEXT-METHOD sends the keymap, the sounds, the programs, the graph, the mesh
and the menu in the order a client can take them, which is the engine's to know.
What is left is what only this game has: where it is seen from and what it is
drawing. The mouse is left to the menu, because this page has buttons on it."
  (call-next-method)
  (lisp-graphics/serve/socket:send-to id (view:grab :lock nil))
  (dolist (pair (frames))
    (lisp-graphics/serve/socket:send-to id (cdr pair) :key (car pair))))

(defmethod game:act ((g orrery) id what)
  "A look turns the camera, a press is offered to the menu, and a key does
whatever it was bound to."
  (declare (ignore id))
  (let ((type (frame:frame-type what)))
    (cond ((string= "look" type)
           (turn (view:look-dx what)))
          ((not (string= "act" type)) nil)
          ((not (lisp-graphics/wire/scene:act-down what)) nil)
          ((string= "pointer" (lisp-graphics/wire/scene:act-name what))
           (multiple-value-bind (on arg which)
               (pressed-at (lisp-graphics/wire/scene:act-x what) (lisp-graphics/wire/scene:act-y what))
             (setf *last-press* (list on arg which))
             (when (equal "menu" on) (%pressed arg))))
          (t (fly (keymap:action (lisp-graphics/wire/scene:act-action what)))))))

(defmethod game:tick :after ((g orrery) seconds)
  (declare (ignore seconds))
  (unless (typep (core:context g) 'app:context)
    (dolist (pair (frames)) (lisp-graphics/serve/socket:broadcast (cdr pair) :key (car pair)))))
