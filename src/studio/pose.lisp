(defpackage #:lisp-graphics/studio/pose
  (:use #:cl #:lisp-graphics/scene #:lisp-graphics/studio/model)
  (:local-nicknames (#:display #:lisp-graphics/scene/display) (#:rig #:lisp-graphics/scene/rig)
                    (#:motion #:lisp-graphics/gl/motion) (#:reach #:lisp-graphics/studio/reach)
                    (#:recipes #:lisp-graphics/studio/recipes))
  (:export #:available-p #:active-p #:projected-joints #:hint #:begin #:update-drag #:dragging-p #:cancel))
(in-package #:lisp-graphics/studio/pose)

(defun available-p ()
  "True when an editable figure is selected outside play mode."
  (and (not (run-id *work*)) (rig-info) (equal (kind (node)) (field (rig-info) "kind"))))

(defun active-p ()
  "True when the Pose tool can display a skeleton over the selected actor."
  (and (equal (tool *work*) "pose") (available-p)))

(defun bend ()
  (and (not (original *work*)) (recipes:reach-enabled-p)
       (gethash (joint *work*) (elbows *work*))))

(defun hint ()
  "Explain the next available pose action for the current rig and provider state."
  (cond ((original *work*) "Original pose    /    Switch to Corrected to edit")
        ((not (recipes:reach-enabled-p)) "Select a joint    /    Connect 3dpipeline for wrist handles")
        ((bend) "Drag ring to reach    /    Diamond bends elbow    /    Arrows lock an axis    /    Esc cancels")
        (t "Click the wrist    /    Ctrl-click its elbow or choose it in the Inspector")))

(defun turn (x z angle)
  (values (+ (* x (cos angle)) (* z (sin angle)))
          (- (* z (cos angle)) (* x (sin angle)))))

(defun project-point (actor x y z)
  (destructuring-bind (cx cz width yaw tilt) (coerce (camera *work*) 'list)
    (multiple-value-bind (ax ay az angle) (position-of actor)
      (let ((scale (property actor "scale")))
        (multiple-value-bind (a b) (turn (* x scale) (* z scale) angle)
          (multiple-value-bind (u d) (turn (+ a (- ax cx)) (+ b (- az cz)) (- yaw))
            (let ((v (- (* (sin tilt) d) (* (cos tilt) (+ (- ay 1) (* scale y))))))
              (cons (+ 500 (* 1000 (/ u width))) (+ 312.5 (* 1000 (/ v width)))))))))))

(defun project (actor pose skeleton k)
  (multiple-value-bind (x y z) (motion:world-joint skeleton pose k)
    (project-point actor x y z)))

(defun axis-directions (angle tilt)
  (let ((c (cos angle)) (s (sin angle)) (k (sin tilt)))
    (list (list "x" c (* (- s) k) "#ff827d")
          (list "y" 0 (- (cos tilt)) "#83e8a7")
          (list "z" s (* c k) "#69aaff"))))

(defun offset (actor handle dx dy)
  "Invert the orthographic camera in the view plane or along the selected model axis."
  (let* ((cam (camera *work*)) (tilt (aref cam 4))
         (angle (- (nth-value 3 (position-of actor)) (aref cam 3)))
         (scale (/ (aref cam 2) (property actor "scale")))
         (axis (assoc handle (axis-directions angle tilt) :test #'equal)))
    (if axis
        (let* ((a (second axis)) (b (third axis)) (sq (+ (* a a) (* b b))))
          (when (< sq .02) (error "Orbit to expose the selected axis"))
          (let ((amount (* scale (/ (+ (* a dx) (* b dy)) sq))))
            (map 'vector (lambda (k) (if (equal handle k) amount 0)) '("x" "y" "z"))))
        (multiple-value-bind (x z) (turn dx (* dy (sin tilt)) (- angle))
          (vector (* scale x) (* scale (- dy) (cos tilt)) (* scale z))))))

(defstruct stroke handle x y world preview goal limited (serial 0))
(defun dragging-p ()
  "True when the current gesture is a pose edit awaiting release or cancellation."
  (stroke-p (gesture *work*)))

(defun preview-world (world)
  (setf (display:live-world *game*) world)
  (unless (display:dirty *game*) (setf (display:dirty *game*) :pose)))

(defun begin (req)
  "Begin a wrist or elbow drag with independent baseline and preview worlds."
  (let ((handle (field req "handle")))
    (unless (and (active-p) (bend) (null (gesture *work*))
                 (member-of handle '("wrist" "pole" "x" "y" "z")))
      (error "Choose a wrist and elbow before posing"))
    (let ((world (edit-world)))
      (setf (gesture *work*)
            (make-stroke :handle handle :x (num (field req "x")) :y (num (field req "y"))
                         :world world :preview (edit-world)))
      (preview-world world))))

(defun cancel ()
  "Discard a temporary pose and restore its starting world without creating undo history."
  (when (dragging-p)
    (preview-world (stroke-world (gesture *work*)))
    (setf (gesture *work*) nil)))

(defun prepare (req)
  (unless (dragging-p) (error "No active pose drag"))
  (let* ((d (gesture *work*)) (handle (stroke-handle d))
         (dx (- (num (field req "x")) (stroke-x d)))
         (dy (- (num (field req "y")) (stroke-y d)))
         (actor (locate (stroke-world d) (selected *work*)))
         (delta (offset actor handle dx dy)))
    (incf (stroke-serial d))
    (when (or (< (+ (* dx dx) (* dy dy)) .000004)
              (every (lambda (n) (< (abs n) 1d-8)) delta))
      (setf (stroke-goal d) nil (stroke-limited d) nil)
      (preview-world (stroke-world d))
      (when (equal (field req "op") "pose-end") (cancel))
      (return-from prepare nil))
    (let ((request (object "bend" (write-to-string (bend)) "handle" handle
                           "x" (aref delta 0) "y" (aref delta 1) "z" (aref delta 2))))
      (values d (stroke-serial d) request (reach:recipe request actor)))))

(defun projected-target (d result)
  (let* ((actor (locate (stroke-world d) (selected *work*)))
         (pole (equal (stroke-handle d) "pole"))
         (target (field (field result "measurements") (if pole "pole" "requested_wrist"))))
    (apply #'project-point actor (coerce target 'list))))

(defun update-drag (req)
  "Solve outside the game lock. A superseded request cannot overwrite a newer preview."
  (multiple-value-bind (d serial request recipe)
      (bordeaux-threads:with-lock-held ((display:scene-lock *game*)) (prepare req))
    (when d
      (let ((result (recipes:solve recipe)))
        (bordeaux-threads:with-lock-held ((display:scene-lock *game*))
          (when (and (eq d (gesture *work*)) (= serial (stroke-serial d)))
            (let* ((key (selected *work*)) (preview (stroke-preview d))
                   (keys (reach:solved-keys request result (locate (stroke-world d) key)
                                            (locate preview key))))
              (if (equal (field req "op") "pose-end")
                  (progn
                    (setf (gesture *work*) nil)
                    (commit (if (equal (stroke-handle d) "pole") "Key elbow bend"
                                (recipes:reach-label result))
                            (lambda () (setf (gethash "keys" (props (node))) keys))))
                  (progn
                    (setf (stroke-goal d) (projected-target d result)
                          (stroke-limited d) (eq t (field (field result "measurements") "reach_clamped")))
                    (preview-world preview))))))))))

(defun projected-joints (actor)
  "Project the sampled skeleton into the shared 1000 by 625 editor view.
The origin is top left. Scale offsets from the center by viewport width."
  (multiple-value-bind (pose skeleton) (rig:figure-pose actor (original *work*))
    (map 'vector (lambda (k) (project actor pose skeleton k))
         (loop for i below (length (field (rig-info) "joints")) collect i))))
