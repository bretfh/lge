(defpackage #:lisp-graphics/scene/build
  (:use #:cl #:lisp-graphics/scene/document #:lisp-graphics/scene/play)
  (:import-from #:lisp-graphics/scene/play #:box-shapes #:distance-squared #:turn)
  (:export #:terrain-cell #:terrain-stroke))
(in-package #:lisp-graphics/scene/build)

(defun floor-shapes (a)
  (let ((depth (property a "thickness")))
    (list (block-shape a 0 (* -.5 depth) 0 (property a "width") depth (property a "depth") (property a "colour") t))))

(defun opening-shapes (a)
  (let* ((width (property a "width")) (height (property a "height")) (depth (property a "depth"))
         (side (property a "side")) (lintel (property a "lintel")) (colour (property a "colour")))
    (cons (block-shape a 0 (+ height (* .5 lintel)) 0 (+ width (* 2 side)) lintel depth colour t)
          (loop for sign in '(-1 1)
                collect (block-shape a (* .5 sign (+ width side)) (* .5 height) 0 side height depth colour t)))))

(defun stair-shapes (a)
  (let ((count (property a "steps")) (rise (property a "rise")) (run (property a "tread")))
    (loop for i from 1 to count for height = (* i rise)
          collect (block-shape a 0 (* .5 height) (* run (- (* .5 (1+ count)) i))
                               (property a "width") height run (property a "colour") t))))

(register-kind "Wall" '(("width" 4 .05 200) ("height" 3 .02 200) ("depth" .2 .02 200)
                        ("colour" "#8294ab") ("solid" 1 0 1 "integer"))
  :draw 'box-shapes :field-units '(("width" . "scene units") ("height" . "scene units") ("depth" . "scene units"))
  :documentation "An upright wall measured from its base. Rotate around its center with yaw.")
(register-kind "Floor" '(("width" 6 .05 200) ("depth" 6 .05 200) ("thickness" .15 .01 20) ("colour" "#697883"))
  :draw 'floor-shapes :field-units '(("width" . "scene units") ("depth" . "scene units") ("thickness" . "scene units"))
  :documentation "A solid platform. Its top surface is at the node's height.")
(register-kind "Opening" '(("width" 1.6 .1 100) ("height" 2.2 .1 100) ("side" 1 .01 50)
                           ("lintel" .8 .01 50) ("depth" .2 .02 200) ("colour" "#8294ab"))
  :draw 'opening-shapes :field-units '(("width" . "scene units") ("height" . "scene units") ("depth" . "scene units"))
  :documentation "A wall with an open passage. Width and height measure the clear opening."
  :field-help '(("side" . "Width of the wall on each side.") ("lintel" . "Height of the wall above the opening.")))
(register-kind "Stairs" '(("steps" 8 1 48 "integer") ("rise" .18 .01 .3) ("tread" .35 .28 3)
                          ("width" 2 .1 50) ("colour" "#9eafbd"))
  :draw 'stair-shapes :field-units '(("width" . "scene units") ("rise" . "scene units") ("tread" . "scene units"))
  :documentation "Steps ascend toward local negative Z. Rise and tread are the height and depth of each step.")

(defun zone-step (actor dt)
  (declare (ignore dt))
  (let ((inside (some (lambda (player) (and (player-p player) (<= (distance-squared player actor) (expt (property actor "radius") 2))))
                      (world-actors *world*))))
    (unless (eq (not inside) (zerop (state actor "inside")))
      (setf (state actor "inside") (if inside 1 0))
      (when (if (zerop (property actor "exit")) inside (not inside)) (signal-target actor)))))

(defun wait-start (actor)
  (setf (state actor "remaining") (property actor "delay") (state actor "armed") 1))

(defun wait-step (actor dt)
  (unless (nth-value 1 (gethash "armed" (actor-state actor)))
    (setf (state actor "armed") 0)
    (when (plusp (property actor "on")) (wait-start actor)))
  (when (and (plusp (state actor "armed")) (<= (decf (state actor "remaining") dt) 0))
    (if (plusp (property actor "loop"))
        (incf (state actor "remaining") (property actor "delay"))
        (setf (state actor "armed") 0))
    (signal-target actor)))

(register-kind "Zone" '(("radius" 2 .01 200) ("exit" 0 0 1 "integer") ("route" 0 0 99 "integer") ("order" 1 1 999 "integer"))
  :step 'zone-step :field-help '(("route" . "Assign a Patrol route number, or zero to exclude this zone.")
                                 ("order" . "Visit lower numbers first. Ties follow scene order."))
  :field-units '(("radius" . "scene units"))
  :documentation "Send an event when the first player enters this radius, or when the last leaves with Exit enabled.")
(register-kind "Wait" '(("delay" 1 .01 3600) ("on" 0 0 1 "integer") ("loop" 0 0 1 "integer"))
  :step 'wait-step :receive 'wait-start :spatial nil :field-units '(("delay" . "seconds"))
  :documentation "Wait for an event, then send one after Delay seconds. On starts the timer at scene start. Loop repeats it.")

(register-kind "Camera" '(("span" 14 1 400) ("tilt" 36 1 89) ("on" 1 0 1 "integer"))
  :step 'activate-camera :receive 'switch-camera
  :field-units '(("span" . "scene units") ("tilt" . "degrees"))
  :documentation "Focus the play view here. The first enabled camera sets the view. An event cuts to this camera.")
(register-kind "Light" '(("colour" "#fff3de") ("intensity" 1.2 0 10) ("radius" 14 .01 500)
                         ("shadows" 1 0 1 "integer") ("on" 1 0 1 "integer"))
  :field-units '(("radius" . "scene units"))
  :documentation "Tint nearby objects. With shadows, solid boxes block the light reaching each object.")

(defun terrain-cell (actor point)
  "The ground cell under the world point XYZ, or NIL beyond this terrain."
  (multiple-value-bind (x y z yaw) (position-of actor)
    (declare (ignore y))
    (multiple-value-bind (u v) (turn (- (elt point 0) x) (- (elt point 2) z) (- yaw))
      (let ((column (+ 4 (round u (property actor "size"))))
            (row (+ 4 (round v (property actor "size")))))
        (when (and (<= 0 column 8) (<= 0 row 8)) (+ column (* 9 row)))))))

(defun terrain-stroke (actor indices tool)
  "Copy ACTOR's height field, applying TOOL once per cell. The returned field is a scene property."
  (let* ((before (property actor "cells"))
         (cells (if (plusp (length before)) (copy-seq before) (make-array 81 :initial-element #(0 "")))))
    (dolist (i (remove-duplicates indices) cells)
      (destructuring-bind (level color) (coerce (aref cells i) 'list)
        (setf (aref cells i)
              (ecase tool
                (:raise (vector (min 40 (1+ level)) color))
                (:lower (vector (max 0 (1- level)) color))
                (:level (vector 0 color))
                (:paint (vector level (property actor "paint")))
                (:erase (vector level ""))))))))

(defun terrain-shapes (actor)
  (when (smooth-ground-p actor) (return-from terrain-shapes))
  (let ((cells (property actor "cells")) (size (property actor "size")))
    (loop for i below 81 for cell = (when (plusp (length cells)) (aref cells i))
          for height = (if cell (* .2 (aref cell 0)) 0)
          for color = (if (and cell (plusp (length (aref cell 1)))) (aref cell 1) (property actor "colour"))
          collect (block-shape actor (* size (- (mod i 9) 4)) (* .5 (- height .15)) (* size (- (floor i 9) 4))
                               size (+ height .15) size color t))))

(register-kind "Terrain" '(("size" 1 .75 8) ("colour" "#557963") ("paint" "#c59966") ("smooth" 0 0 1 "integer") ("cells" #() nil nil "terrain"))
  :draw 'terrain-shapes :field-units '(("size" . "scene units"))
  :documentation "Nine by nine ground cells. Each lift adds 0.2 units. Players can step up one level at a time."
  :field-help '(("size" . "Width of one ground cell.") ("paint" . "Color applied with the Paint brush.")
                ("smooth" . "Join the painted height samples with a continuous surface for rendering, travel and picking.")))

(register-kind "Sky" '(("colour" "#9bbadd") ("fog" .45 0 1) ("start" 6 0 500) ("distance" 25 .1 500)
                       ("ambient" .7 0 2) ("on" 1 0 1 "integer"))
  :spatial nil :field-units '(("start" . "scene units") ("distance" . "scene units"))
  :documentation "Tint the background and fade distant objects toward it. The first enabled sky controls the scene."
  :field-help '(("ambient" . "Base illumination before nearby lights.")
                ("start" . "Distance before haze begins.") ("distance" . "Depth of the transition to full haze.")))

(defun touch-step (actor dt)
  (declare (ignore dt))
  (multiple-value-bind (x y z yaw) (position-of actor)
    (let ((touching
            (loop for player in (world-actors *world*) thereis
              (and (player-p player)
                   (multiple-value-bind (u v w) (position-of player)
                     (multiple-value-bind (dx dz) (turn (- u x) (- w z) (- yaw))
                       (and (<= -.15 (- v y) .16) (<= (abs dx) .87) (<= (abs dz) .87))))))))
      (when (and touching (zerop (state actor "enabled"))) (signal-target actor))
      (setf (state actor "enabled") (if touching 1 0)))))

(register-kind "Touch" '(("colour" "#f09a50")) :draw 'lisp-graphics/scene/play::button-shapes :step 'touch-step
  :documentation "A pressure pad. The first player to step on it sends one event until the pad is clear.")

(defun move-step (actor dt)
  (let ((amount (state actor "amount")) (goal (state actor "enabled")))
    (unless (= amount goal)
      (let* ((delta (/ dt (property actor "duration")))
             (next (if (< amount goal) (min 1 (+ amount delta)) (max 0 (- amount delta)))))
        (loop for key in '("x" "y" "z") for distance in '("dx" "dy" "dz")
              do (incf (gethash key (actor-properties actor)) (* (- next amount) (property actor distance))))
        (setf (state actor "amount") next)
        (when (= next goal) (signal-target actor))))))

(register-kind "Move" '(("dx" 0 -500 500) ("dy" 2 -500 500) ("dz" 0 -500 500) ("duration" 1 .01 600))
  :step 'move-step :receive 'lisp-graphics/scene/play::toggle
  :field-units '(("duration" . "seconds") ("dx" . "scene units") ("dy" . "scene units") ("dz" . "scene units"))
  :documentation "Move this branch by the given distances. A new event reverses travel. Arrival emits another event.")

(defun switch-camera (actor)
  (setf (state actor "requested") 1))

(defun activate-camera (actor dt)
  (declare (ignore dt))
  (when (plusp (state actor "requested"))
    (dolist (other (world-actors *world*))
      (when (equal "Camera" (actor-kind other))
        (setf (gethash "on" (actor-properties other)) (if (eq actor other) 1 0))))
    (setf (state actor "requested") 0)))

(defun request-spawn (a) (setf (state a "requested") 1))

(defun spawn-step (a dt)
  (declare (ignore dt))
  (when (or (plusp (state a "requested")) (and (zerop (state a "started")) (plusp (property a "on"))))
    (let ((player (find-if #'player-p (world-actors *world*))))
      (when player
        (multiple-value-bind (x y z yaw) (position-of a)
          (multiple-value-bind (u v w angle)
              (if (actor-parent player) (position-of (actor-parent player)) (values 0 0 0 0))
            (multiple-value-bind (dx dz) (turn (- x u) (- z w) (- angle))
              (let ((table (actor-properties player)))
                (setf (gethash "x" table) dx (gethash "y" table) (- y v) (gethash "z" table) dz
                      (gethash "yaw" table) (- (mod (+ 180 (* (- yaw angle) (/ 180 pi))) 360) 180))
                (remhash "baseY" (actor-state player))))))))
    (setf (state a "requested") 0))
  (setf (state a "started") 1))

(register-kind "Spawn" '(("on" 0 0 1 "integer"))
  :receive 'request-spawn :step 'spawn-step
  :documentation "Place the player at this marker on an event, or at the first tick with On enabled.")
