(in-package #:lisp-graphics/scene/rig)


(defun performance-row (rows type joint)
  "Find a constraint or masked layer on JOINT."
  (find-if (lambda (row) (and (equal (aref row 0) type) (equal (aref row 1) joint))) rows))

(defun set-performance (rows type joint &rest parameters)
  "Replace one rule, or remove it when no parameters are given."
  (let ((others (remove (performance-row rows type joint) rows)))
    (if parameters (concatenate 'vector others (list (apply #'vector type joint parameters))) others)))

(defun valid-performance (type rows)
  (let ((info (rig-info type)) (seen (make-hash-table :test #'equal)))
    (flet ((clip-p (n) (and (integerp n) (<= 0 n (1- (length (field info "clips")))))))
      (and (vectorp rows) (not (stringp rows)) (<= (length rows) 512)
           (loop for row across rows always
             (and (vectorp row) (<= 3 (length row))
                  (let ((key (aref row 0)) (name (aref row 1)) (param (aref row 2)))
                    (if (equal key "event")
                        (and (= (length row) 4) (clip-p name) (<= 0 param 1)
                             (stringp (aref row 3)) (<= 1 (length (aref row 3)) 64))
                        (let ((j (position name (field info "joints") :test #'equal)))
                          (and j (not (gethash (list key j) seen)) (setf (gethash (list key j) seen) t)
                               (cond ((equal key "limit") (and (= 3 (length row)) (<= 0 param 180)))
                                     ((equal key "layer") (and (= 4 (length row)) (clip-p param) (<= 0 (aref row 3) 1)))
                                     ((equal key "pin")
                                      (let* ((parents (field info "parents")) (parent (aref parents j)))
                                        (and (>= parent 0) (>= (aref parents parent) 0)
                                             (= 6 (length row)) (stringp param) (<= (length param) 1024)
                                             (loop for k from 3 to 5 always (<= -10000 (aref row k) 10000))))))))))))))))
(setf lisp-graphics/scene/document::*valid-performance* #'valid-performance)

(defun performance-events (actor dt)
  (when (and (plusp dt) (plusp (property actor "rate")))
    (loop for row across (property actor "performance")
          when (and (equal (aref row 0) "event") (= (aref row 1) (property actor "clip")))
            do (let* ((duration (skin:duration (clip-of actor (aref row 1))))
                      (speed (/ (property actor "rate") duration))
                      (now (+ (property actor "phase") (* speed (world-clock *world*))))
                      (end (- now (aref row 2))) (start (- end (* speed dt))))
                 (loop repeat (- (floor (+ end 1d-6)) (floor (+ start 1d-6)))
                       do (setf (state actor "lastEvent") (aref row 3))
                          (incf (state actor "eventCount"))
                          (signal-target actor))))))

(defun limit-joint (rig pose j degrees)
  (let* ((q (mapcar (lambda (x) (float x 1f0)) (second (aref (glb:model-rests (rig-model rig)) j))))
         (max (* degrees (/ pi 180))))
    (multiple-value-bind (x y z)
        (multiple-value-call #'motion::scaled-angle-axis
          (multiple-value-call #'motion::q-abs
            (multiple-value-call #'motion::q* (apply #'motion::q-inverse q) (motion::local-rotation pose j))))
      (let ((m (sqrt (+ (* x x) (* y y) (* z z)))))
        (when (> m max)
          (let ((s (float (/ max m) 1f0)))
            (multiple-value-call #'motion::set-local-rotation pose j
              (multiple-value-call #'motion::q* (values-list q) (motion::from-scaled-angle-axis (* s x) (* s y) (* s z))))))))))

(defun surface-center (prop)
  (let ((mesh (actor-asset prop)))
    (if mesh
        (let ((p (field (field mesh "artifact") "positions")) (s (property prop "scale")))
          (flet ((axis (k) (* .5 s (+ (loop for i from k below (length p) by 3 minimize (aref p i))
                                      (loop for i from k below (length p) by 3 maximize (aref p i))))))
            (values (axis 0) (* s (loop for i from 1 below (length p) by 3 maximize (aref p i))) (axis 2))))
        (values 0 (or (property prop "height") 0) 0))))

(defun pin-target (world actor row)
  (let* ((id (aref row 2)) (prop (unless (equal id "") (locate world id)))
         (x (aref row 3)) (y (aref row 4)) (z (aref row 5)))
    (unless (or prop (equal id "")) (return-from pin-target nil))
    (when prop
      (when (loop for a = prop then (actor-parent a) while a thereis (or (eq actor a) (equal (actor-kind a) "Socket")))
        (return-from pin-target nil))
      (multiple-value-bind (u v w yaw) (position-of prop)
        (multiple-value-bind (a b c) (surface-center prop)
          (multiple-value-bind (dx dz) (lisp-graphics/scene/play::turn (+ a x) (+ c z) yaw)
            (setf x (+ u dx) y (+ v b y) z (+ w dz))))))
    (multiple-value-bind (u v w yaw) (position-of actor)
      (multiple-value-bind (dx dz) (lisp-graphics/scene/play::turn (- x u) (- z w) (- yaw))
        (map 'list (lambda (n) (float (/ n (property actor "scale")) 1f0)) (list dx (- y v) dz))))))

(defun pin-joint (skeleton pose end target)
  (let* ((parents (skin:parents skeleton)) (mid (aref parents end)) (root (aref parents mid)))
    (multiple-value-bind (x y z qx qy qz qw) (motion:world-joint skeleton pose end)
      (multiple-value-bind (u v w) (motion:world-joint skeleton pose root)
        (let ((pole (if (> (abs (- x u)) (abs (- y v))) '(0.0 1.0 0.0) '(1.0 0.0 0.0))))
          (unless (and (= x u) (= y v) (= z w))
            (apply #'motion:reach skeleton pose root mid end
                   (append target (list qx qy qz qw) (mapcar #'+ (list u v w) pole)))))))))

(defun perform-pose (actor world pose original)
  (let ((rows (property actor "performance")))
    (unless (or original (zerop (length rows)))
      (let* ((rig (rig-of actor)) (skeleton (rig-skeleton rig)))
        (loop for row across rows when (equal (aref row 0) "layer")
              do (let* ((index (aref row 2)) (clip (clip-of actor index)) (duration (skin:duration clip))
                        (time (if world (anim:clip-time actor world duration) (* (property actor "phase") duration)))
                        (layer (corrected-pose actor clip time index))
                        (mask (motion:joint-mask skeleton (list (aref row 1)) :weight (aref row 3))))
                   (motion:blend-masked pose layer mask pose)))
        (when world
          (loop for row across rows when (equal (aref row 0) "pin")
                do (let ((target (pin-target world actor row)))
                     (when target (pin-joint skeleton pose (joint-named actor (aref row 1)) target)))))
        (loop for row across rows when (equal (aref row 0) "limit")
              do (limit-joint rig pose (joint-named actor (aref row 1)) (aref row 2))))))
  pose)

(defun contact-error (actor world joint)
  "Distance in scene units between JOINT and its requested contact after limits.
Return NIL for an unpinned joint or an unresolved prop."
  (let* ((row (performance-row (property actor "performance") "pin" joint))
         (goal (and row (pin-target world actor row))))
    (when goal
      (multiple-value-bind (pose skel) (shown-pose actor world)
        (let ((actual (multiple-value-list (motion:world-joint skel pose (joint-named actor joint)))))
          (* (property actor "scale") (sqrt (loop for u in goal for v in actual sum (expt (- u v) 2)))))))))

(defun bake-clip (actor world &key (rate 30))
  "Bake the current figure into one standalone animation on a detached .rig source.
Sample masked layers, pins and joint limits with props at their current transforms."
  (let* ((source (rig-source (rig-of actor))) (info (field source "model")) (index (property actor "clip"))
         (duration (skin:duration (clip-of actor index))) (steps (ceiling (* rate duration)))
         (n (length (field info "joints"))) (tracks (make-array n))
         (sample (lisp-graphics/scene/document::copy-actor actor)))
    (unless (and (<= 1 rate 240) (<= (* n (1+ steps)) 1000000)) (error "Bake fewer samples"))
    (setf (actor-properties sample) (alexandria:copy-hash-table (actor-properties actor))
          (gethash "rate" (actor-properties sample)) 0)
    (dotimes (j n)
      (setf (aref tracks j) (vector (make-array (1+ steps)) (make-array (1+ steps)) (make-array (1+ steps)))))
    (loop for i from 0 to steps for phase = (/ (float i 1d0) steps)
          do (setf (gethash "phase" (actor-properties sample)) phase)
             (let ((pose (shown-pose sample world)))
               (loop for joint across tracks for at from 0 by 10
                     do (loop for channel across joint for start in '(0 3 7) for end in '(3 7 10)
                              do (setf (aref channel i) (concatenate 'vector (vector (* phase duration))
                                                                     (subseq pose (+ at start) (+ at end))))))))
    (setf (gethash "clips" info) (vector (aref (field info "clips") index))
          (gethash "durations" info) (vector duration)
          (gethash "tracks" source) (vector tracks))
    source))


(defun map-settings (info rows encode)
  (let ((clips (field info "clips")) (joints (field info "joints")))
    (map 'vector
         (lambda (row)
           (let* ((copy (copy-seq row)) (kind (aref row 0)) (event (equal kind "event"))
                  (channel (cond (event 1) ((equal kind "layer") 2))))
             (unless event (unique-channel (aref row 1) joints))
             (when channel
               (let* ((value (aref row channel)) (name (if encode (aref clips value) value))
                      (index (unique-channel name clips)))
                 (setf (aref copy channel) (if encode name index))))
             copy))
         rows)))

(defun clip-source (actor)
  "Store local correction keys, contact settings, layers, limits and events by name."
  (let* ((info (rig-data (rig-of actor))) (data (named-corrections info (property actor "keys"))))
    (setf (gethash "performance" data) (map-settings info (property actor "performance") t))
    data))

(defun clip-settings (actor source)
  "Resolve a named clip on ACTOR. Return its merged keys and settings, retaining
existing settings for legacy clips. Reject mismatched channels before applying."
  (let* ((info (rig-data (rig-of actor))) (keys (retarget-corrections info source (property actor "keys")))
         (rows (field source "performance"))
         (resolved (if rows (map-settings info rows nil) (property actor "performance"))))
    (unless (valid-performance (actor-kind actor) resolved) (error "Invalid clip settings"))
    (values keys resolved)))
