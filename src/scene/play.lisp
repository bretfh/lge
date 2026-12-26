(defpackage #:lisp-graphics/scene/play
  (:use #:cl #:lisp-graphics/scene/document)
  (:export #:player-p #:position-of #:shapes #:block-shape #:*world* #:advance #:trigger #:signal-target #:state
           #:mesh-points #:mesh-indices #:collision-shapes))
(in-package #:lisp-graphics/scene/play)

(defun turn (x z yaw)
  (let ((s (sin yaw)) (c (cos yaw)))
    (values (+ (* c x) (* s z)) (- (* c z) (* s x)))))

(defun place-under (actor)
  (let ((place (kind-place (kind-of (actor-kind actor)))))
    (if place (funcall place actor)
        (values (or (property actor "x") 0) (or (property actor "y") 0) (or (property actor "z") 0) (* pi (/ (or (property actor "yaw") 0) 180))))))
(defun position-of (actor)
  "Return four values in world space, X, Y, Z and yaw in radians.
Node properties store yaw in degrees. Parent rotations and translations
are composed here. Local mesh scale is applied separately."
  (multiple-value-bind (x y z yaw) (place-under actor)
    (loop for up = (actor-parent actor) then (actor-parent up) while up
          do (multiple-value-bind (ux uy uz angle) (place-under up)
               (multiple-value-setq (x z) (turn x z angle))
               (incf x ux) (incf y uy) (incf z uz) (incf yaw angle)))
    (values x y z yaw)))

(defun block-shape (actor x y z width height depth colour &optional solid)
  "Make a box centered at the actor-local offset X, Y, Z. Dimensions are
full lengths. COLOUR is a hex string such as #52e3bc. Pass T for SOLID
to block movement. Return a vector of actor path, world X, Y, Z, width,
height, depth, yaw in radians, colour and a numeric solid flag."
  (multiple-value-bind (ax ay az angle) (position-of actor)
    (multiple-value-bind (dx dz) (turn x z angle)
      (vector (actor-path actor) (+ ax dx) (+ ay y) (+ az dz)
              width height depth angle colour (if solid 1 0)))))

(defun shapes (world)
  "Collect the box vectors returned by all registered draw callbacks.
Use MESH-POINTS and MESH-INDICES for generated triangle surfaces."
  (loop for actor in (world-actors world)
        for fn = (kind-draw (kind-of (actor-kind actor)))
        when fn append (funcall fn actor)))

(register-kind "Mesh" '(("colour" "#819ab5") ("scale" 1 .01 100) ("solid" 1 0 1) ("image" "" nil nil "image") ("repeat" 0 0 200))
  :documentation "A generated surface. Changing the recipe rebuilds every instance of this scene."
  :field-help '(("solid" . "Enable the boxes supplied by the generator. A mesh without boxes stays passable.")
                ("scale" . "Multiply the vertices and collision boxes by the same factor.")
                ("image" . "A drawing or picture for the surface, multiplied by the colour.")
                ("repeat" . "How wide one copy of the image is. At 0 it is one scene unit wide.")))

(defun mesh-indices (actor)
  "Return the shared zero-based triangle indices for a Mesh actor.
Read three consecutive entries per triangle. Multiply an index by three
to address its XYZ triple in MESH-POINTS. Treat the indices as read-only."
  (field (field (actor-asset actor) "artifact") "indices"))

(defun mesh-points (actor)
  "World-space coordinates shared by triangle rendering and surface picking."
  (let* ((p (field (field (actor-asset actor) "artifact") "positions"))
         (scale (property actor "scale")) (out (make-array (length p) :element-type 'double-float)))
    (multiple-value-bind (x y z yaw) (position-of actor)
      (loop for i below (length p) by 3 do
        (multiple-value-bind (u v) (turn (aref p i) (aref p (+ i 2)) yaw)
          (setf (aref out i) (float (+ x (* scale u)) 1d0)
                (aref out (1+ i)) (float (+ y (* scale (aref p (1+ i)))) 1d0)
                (aref out (+ i 2)) (float (+ z (* scale v)) 1d0)))))
    out))

(defun collision-shapes (world)
  "Return drawable boxes plus transformed colliders from solid Mesh actors.
The last element of each box is its solid flag. Only positive flags block
movement. A mesh without a supplied box has no collision volume."
  (append (shapes world)
          (loop for a in (world-actors world)
                when (and (actor-asset a) (plusp (property a "solid"))) append
                (loop for row across (field (field (actor-asset a) "artifact") "colliders" #())
                      for scaled = (map 'list (lambda (v) (* (property a "scale") v)) row)
                      collect (apply #'block-shape a (append scaled (list "#ffffff" t)))))))

(defun state (a key)
  "Read a transient actor state value, defaulting to zero. SETF updates it
in this world. Use PROPERTY for authored settings."
  (field (actor-state a) key 0))
(defun (setf state) (v a key) (setf (gethash key (actor-state a)) v))
(defun is-kind (a type) (equal (actor-kind a) type))

(defun signal-target (actor)
  "Deliver ACTOR's event synchronously to its configured receiver.
Do nothing when disconnected. A Gate sends its event when fully open."
  (let ((target (actor-target actor)))
    (when target
      (funcall (kind-receive (kind-of (actor-kind target))) target))))

(defun toggle (a)
  (setf (state a "enabled") (- 1 (state a "enabled"))))

(defun gate-step (a dt)
  (let* ((old (state a "amount")) (goal (state a "enabled"))
         (by (* (float dt 1d0) (property a "speed")))
         (next (if (> goal old) (min goal (+ old by)) (max goal (- old by)))))
    (setf (state a "amount") next)
    (when (and (< old 1) (= next 1)) (signal-target a))))

(defun gate-shapes (a)
  (let* ((w (property a "width")) (h (property a "height"))
         (colour (property a "colour")) (lift (* h (state a "amount"))))
    (append
     (loop for side in '(-1 1) collect
       (block-shape a (* side .5 w) (* h .5) 0 .34 h .52 "#647a91" t))
     (list (block-shape a 0 (+ h .12) 0 (+ w .55) .28 .65 "#94a9be" t)
           (block-shape a 0 (+ lift (* h .48)) 0 (- w .32) (* h .96) .17 colour t)
           (block-shape a 0 (+ lift (* h .5)) .11 .18 (* h .93) .1 "#f4cb7c")
           (block-shape a 0 (+ h .36) 0 .54 .25 .54 colour)))))

(defun box-shapes (a)
  (let ((h (property a "height")))
    (list (block-shape a 0 (* .5 h) 0 (property a "width") h (property a "depth")
                       (property a "colour") (plusp (property a "solid"))))))

(defun player-shapes (a)
  (list (block-shape a 0 .38 0 .55 .76 .48 (property a "colour"))
        (block-shape a 0 .98 0 .46 .45 .46 "#fff1c7")
        (block-shape a 0 1 .23 .39 .17 .08 "#203449")))

(defun button-shapes (a)
  (list (block-shape a 0 .04 0 1.2 .08 1.2 "#495779")
        (block-shape a 0 .14 0 .95 .13 .95
                     (if (plusp (state a "enabled")) "#63efbb" (property a "colour")))))

(defun counter-shapes (a)
  (loop for i below (property a "goal")
        collect (block-shape a (* .48 i) .32 0 .34 .64 .34
                             (if (< i (state a "count")) (property a "colour") "#4a546a"))))

(register-kind "Group" nil :documentation "An invisible parent. Move or rotate it to transform all its children together.")
(register-kind "Box" '(("width" 1 .05 200) ("height" 1 .02 200) ("depth" 1 .05 200)
                       ("colour" "#7b98b7") ("solid" 1 0 1) ("image" "" nil nil "image") ("repeat" 0 0 200)) :draw 'box-shapes
  :field-units '(("repeat" . "scene units"))
  :field-help '(("image" . "A drawing or picture for every side, multiplied by the colour.")
                ("repeat" . "How wide one copy of the image is. At 0 it covers each side once."))
  :documentation "A rectangular block with its origin at the base. Set Solid to Yes to block the player.")
(register-kind "Player" '(("speed" 4 .1d0 15) ("colour" "#52e3bc")) :draw 'player-shapes
  :documentation "Move with WASD during play. Press E near a gate or switch."
  :field-units '(("speed" . "scene units/s"))
  :field-help '(("speed" . "Travel distance in scene units per second.")))
(register-kind "Gate" '(("width" 3 1 30) ("height" 2.5 1 30)
                        ("speed" 1.5 .1d0 10) ("colour" "#d57b51"))
               :draw 'gate-shapes :step 'gate-step :receive 'toggle
               :field-units '(("speed" . "fraction/s"))
               :documentation "A switch or nearby player toggles this gate. Opened fires each time the gate reaches the top."
               :field-help '(("speed" . "Fraction of full travel per second. A speed of 2 opens the gate in half a second.")))
(register-kind "Switch" '(("colour" "#ffb755")) :draw 'button-shapes
  :documentation "Press E nearby to toggle the indicator and send Activated to the chosen receiver.")
(register-kind "Counter" '(("goal" 2 1 32 "integer") ("colour" "#7aebc5"))
               :draw 'counter-shapes :receive (lambda (a) (incf (state a "count")))
               :documentation "Counts events during play. Connect a gate's Opened event to light one more indicator."
               :field-help '(("goal" . "Number of indicator blocks. The count can keep increasing after all are lit.")))

(defun distance-squared (a b)
  (multiple-value-bind (x y z) (position-of a)
    (multiple-value-bind (u v w) (position-of b)
      (+ (expt (- x u) 2) (expt (- z w) 2) (expt (- y v) 2)))))

(defun nearest (world player)
  (let ((best nil) (distance (* 2.3 2.3)))
    (dolist (a (world-actors world) best)
      (when (member (actor-kind a) '("Gate" "Switch") :test #'equal)
        (let ((d (if player (distance-squared player a) 0)))
          (when (< d distance) (setf distance d best a)))))))

(defun player-p (actor)
  "True for a block Player or a rig with a movement clip assigned."
  (or (is-kind actor "Player")
      (and (eql 0 (search "Rig-" (actor-kind actor)))
           (let ((index (property actor "moveClip"))) (and index (>= index 0))))))

(defun trigger (world &optional path)
  "Toggle a gate or switch at PATH, ignoring distance. Without PATH, use
the closest gate or switch within 2.3 units of the first player. If there
is no player, activate the first gate or switch. Other targets do nothing."
  (let* ((player (find-if #'player-p (world-actors world)))
         (subject (if path (locate world path) (nearest world player))))
    (when subject
      (cond ((is-kind subject "Switch") (toggle subject) (signal-target subject))
            ((is-kind subject "Gate") (toggle subject))))))

(defun blocked-p (world player)
  "Test the block vector directly for each movement axis and avoid rotating
points against axis-aligned walls."
  (multiple-value-bind (x y z) (position-of player)
    (loop for box in (collision-shapes world)
          thereis
          (and (plusp (aref box 9))
               (< (- (aref box 2) (* (aref box 5) .5)) (+ y 1.21))
               (> (+ (aref box 2) (* (aref box 5) .5)) (+ y .001))
               (let ((dx (- x (aref box 1))) (dz (- z (aref box 3))) (yaw (aref box 7)))
                 (unless (zerop yaw) (multiple-value-setq (dx dz) (turn dx dz (- yaw))))
                 (and (< (abs dx) (+ (* .5 (aref box 4)) .27))
                      (< (abs dz) (+ (* .5 (aref box 6)) .27))))))))

(defun walk (world actor keys dt)
  (flet ((down (code) (if (member code keys :test #'equal) 1 0)))
    (let* ((dx (- (down "KeyD") (down "KeyA"))) (dz (- (down "KeyS") (down "KeyW")))
           (distance (* dt (property actor "speed") (if (zerop (* dx dz)) 1 .7071068))))
      (loop for key in '("x" "z") for delta in (list dx dz) unless (zerop delta) do
        (let ((old (property actor key)))
          (setf (gethash key (actor-properties actor)) (+ old (* distance delta)))
          (when (blocked-p world actor)
            (setf (gethash key (actor-properties actor)) old)))))))

(defun move-figure (world actor keys dt)
  "Advance the run clock by accepted displacement. A blocked player returns
to idle and a sliding one advances more slowly. Turn along the shorter arc
by at most half a revolution per 150 milliseconds."
  (let ((x (property actor "x")) (z (property actor "z")))
    (when keys (walk world actor keys dt))
    (let* ((dx (- (property actor "x") x)) (dz (- (property actor "z") z))
           (length (sqrt (+ (* dx dx) (* dz dz))))
           (moving (plusp length))
           (step (/ dt .15)))
      (setf (state actor "moveWeight")
            (float (min 1 (max 0 (+ (state actor "moveWeight") (if moving step (- step))))) 1.0))
      (when moving
        (incf (state actor "moveTime") (/ length (property actor "speed")))
        (let* ((yaw (property actor "yaw"))
               (goal (* (/ 180 pi) (atan (float dx 1d0) (float dz 1d0))))
               (delta (- (mod (+ 180 (- goal yaw)) 360) 180))
               (limit (* 1200 dt)))
          (setf (gethash "yaw" (actor-properties actor))
                (- (mod (+ 180 yaw (max (- limit) (min limit delta))) 360) 180)))))))

(defvar *world* nil "The world being advanced, for a kind's step.")
(defgeneric advance (world seconds &optional keys)
  (:documentation "Advance WORLD in place by SECONDS and return it. Pass held physical
key codes as a list of strings, for example '(\"KeyW\" \"KeyD\"). Each callback
receives a time step of at most 1/120 second for nonnegative durations.
Use TRIGGER for a single interaction such as pressing E.
Match the substep limit to the duration's precision so a 60 Hz tick takes
two substeps on both SBCL and Miser."))
(defmethod advance ((world world) seconds &optional keys)
  (let* ((*world* world) (limit (if (floatp seconds) (float 1/120 seconds) 1/120))
         (steps (max 1 (ceiling seconds limit))) (dt (/ seconds steps)))
    (dotimes (i steps)
      (incf (world-clock world) dt)
      (loop for a in (world-actors world) for fn = (kind-step (kind-of (actor-kind a)))
            do (when fn (funcall fn a dt))
               (cond ((is-kind a "Player") (when keys (walk world a keys dt)))
                     ((player-p a) (move-figure world a keys dt))))))
  world)
