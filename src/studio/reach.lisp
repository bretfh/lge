(defpackage #:lisp-graphics/studio/reach
  (:use #:cl #:lisp-graphics/scene #:lisp-graphics/studio/model)
  (:import-from #:lisp-graphics/studio/commands #:submit-edit)
  (:local-nicknames (#:rig #:lisp-graphics/scene/rig) (#:motion #:lisp-graphics/gl/motion))
  (:export #:recipe #:apply-result #:key-solved #:solved-keys #:bends #:elbow #:path-to))
(in-package #:lisp-graphics/studio/reach)

(defun path-to (joint)
  "List the registered joint indices from the skeleton root through JOINT. Reject cycles."
  (let ((parents (field (figure-info) "parents")) (chain nil))
    (loop for k = joint then (aref parents k) until (minusp k) do
      (when (member k chain) (error "Cyclic joint hierarchy"))
      (push k chain))
    chain))

(defun bends (joint)
  "List valid elbow candidates for JOINT as index and label pairs. Each needs an upper-arm parent."
  (let ((names (field (figure-info) "joints")))
    (loop for (upper bend next) on (path-to joint) while next
          collect (cons bend (format nil "~A / ~A" (aref names bend) (aref names upper))))))

(defun elbow (req)
  "Validate the requested bend index against the selected wrist's ancestry."
  (let ((id (field req "bend")))
    (unless (and (stringp id) (plusp (length id)))
      (error "Choose an elbow below the upper arm"))
    (let ((k (parse-integer id)))
      (unless (assoc k (bends (joint *work*))) (error "Choose an intermediate elbow"))
      k)))

(defun joint-row (pose k)
  (let ((start (* motion:+joint-floats+ k)))
    (loop for i from (+ start 7) below (+ start 10) do
      (unless (< (abs (- (aref pose i) 1)) 1e-6)
        (error "Wrist reach requires unit scale along the joint path")))
    (subseq pose start (+ start 7))))

(defun recipe (req &optional (actor (actor-at)))
  "Encode the sampled rigid chain and model-space target displacement.
Include every helper between elbow and wrist so the provider can preserve twist."
  (unless (rig-of actor)
    (error "Choose a rig first"))
  (when (original *work*) (error "Switch to the corrected pose before solving"))
  (let* ((chain (path-to (joint *work*))) (pose (rig:figure-pose actor))
         (data (object "bend" (position (elbow req) chain)
                       "joints" (map 'vector (lambda (k) (joint-row pose k)) chain)))
         (x (num (field req "x"))) (y (num (field req "y"))) (z (num (field req "z"))))
    (when (= 0 x y z) (error "Enter a wrist offset"))
    (when (equal (field req "handle") "pole")
      (setf (gethash "poleOffset" data) (vector x y z) x 0 y 0 z 0))
    (object "operation" "control/reach" "version" 1
            "parameters" (object "x" x "y" y "z" z)
            "inputs" (object "chain" data))))

(defun correction (base k q)
  (unless (and (vectorp q) (= (length q) 4)
               (< (abs (- 1 (loop for n across q sum (* n n)))) 1d-5))
    (error "Bad wrist rotation"))
  (multiple-value-bind (x y z w) (motion::local-rotation base k)
    (multiple-value-bind (a b c d)
        (motion::q* (- x) (- y) (- z) w (aref q 0) (aref q 1) (aref q 2) (aref q 3))
      (let* ((m (sqrt (+ (* a a) (* b b) (* c c))))
             (scale (if (zerop m) 0 (* (if (minusp d) -1 1) (/ 360 pi) (/ (atan m (abs d)) m)))))
        (list (* a scale) (* b scale) (* c scale))))))

(defun solved-keys (req result actor preview)
  "Convert the provider's three rotations to local corrections against ACTOR's source clip.
Apply them to PREVIEW and check wrist position and orientation in engine playback."
  (let* ((wrist (joint *work*)) (bend (elbow req)) (upper (aref (field (figure-info) "parents") bend))
         (base (rig:figure-pose actor t))
         (clip (property actor "clip")) (phase (property actor "phase")) (keys (property actor "keys"))
         (rotations (field (field result "artifact") "rotations"))
         (metrics (field result "measurements")))
    (unless (and (equal (field result "output") "wrist-rotations/1")
                 (or (not (equal (field req "handle") "pole")) (field metrics "pole"))
                 (equal (field result "frame") "Y-up") (= 3 (length rotations)))
      (error "Expected three local joint rotations"))
    (loop for k in (list upper bend wrist) for q across rotations do
      (setf keys (concatenate 'vector (remove (choice keys clip k phase) keys)
                              (list (apply #'vector clip k phase (correction base k q))))))
    (setf (gethash "keys" (actor-properties preview)) keys)
    (let* ((prior (rig:figure-pose actor)) (free (lisp-graphics/scene/document::copy-actor preview)))
      (setf (lisp-graphics/scene/document:actor-properties free) (alexandria:copy-hash-table (actor-properties preview))
            (gethash "performance" (actor-properties free)) #())
      (multiple-value-bind (pose skeleton) (rig:figure-pose free)
        (let ((limited (rig:figure-pose preview)))
          (when (loop for j in (list upper bend wrist)
                      thereis (loop for i from (+ 3 (* j 10)) repeat 4
                                    thereis (> (abs (- (aref pose i) (aref limited i))) 1d-5)))
            (setf (gethash "reach_clamped" metrics) t)))
        (let* ((actual (multiple-value-list (motion:world-joint skeleton pose wrist)))
               (previous (multiple-value-list (motion:world-joint skeleton prior wrist)))
               (expected (field metrics "reachable_wrist")))
          (unless (> (abs (loop for a in (cdddr actual) for b in (cdddr previous) sum (* a b)))
                     .99999d0)
            (error "Wrist orientation changed during engine playback"))
          (unless (and (= 3 (length expected))
                       (loop for n across expected for v in actual
                             always (< (abs (- n v)) (* 1d-4 (max 1 (abs n))))))
            (error "The solved wrist did not match engine playback")))))
    keys))

(defun key-solved (label keys)
  "Commit the three joints a solve appended to KEYS."
  (let* ((rows (subseq keys (- (length keys) 3))) (first (aref rows 0)))
    (submit-edit (object "op" "joints" "label" label "clip" (aref first 0) "phase" (aref first 2)
                         "rows" (map 'vector (lambda (row) (concatenate 'vector (vector (aref row 1)) (subseq row 3))) rows)))))

(defun apply-result (label req result)
  "Key a verified wrist solution on the selected node."
  (let ((joint (joint *work*)))
    (key-solved label (solved-keys req result (actor-at) (locate (edit-world) (selected *work*))))
    (setf (gethash joint (elbows *work*)) (elbow req))))
