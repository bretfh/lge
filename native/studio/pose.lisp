(in-package #:lge2/studio/native)

;; Clip preview is private to the viewport. No play session, ticks or
;; authoring commands are recorded until an edit is actually committed.
(defvar *preview-clip* nil)
(defvar *preview-rate* nil)

(defun tempo ()
  (or *preview-rate* (property (actor-at) "rate")))

(defun set-tempo (request)
  (assert (pose:active-p))
  (let ((rate (num (field request "value"))))
    (unless (<= 0 rate 8) (error "Tempo must be between 0 and 8"))
    (cond ((equal (field request "op") "preview-tempo")
           (setf *preview-rate* rate *refresh* :pose))
          ((/= rate (property (actor-at) "rate"))
           ;; The shared edit rebuilds the world at the authored start phase.
           ;; Carry only the running playhead across that rebuild.
           (let ((phase (property (actor-at) "phase")))
             (lge2/studio::command (object "op" "property" "key" "rate" "value" rate) :render nil)
             (when *preview-clip*
               (setf (gethash "phase" (actor-properties (actor-at))) phase)))))))

(defun preview-key (request)
  (setf (gethash "op" request) "key")
  (let* ((edit (lge2/studio/commands:operation-request request))
         (candidate (nth-value 1 (lge2/studio/core:preview (writer *work*) edit))))
    (pose::preview-world (instantiate candidate (scene-id *work*)))))

(defun preview-step (dt)
  (let* ((a (actor-at)) (i (property a "clip"))
         (duration (aref (field (rig-info) "durations") i)))
    (when (plusp (tempo))
      (setf (gethash "phase" (actor-properties a))
            (mod (+ (property a "phase") (/ (* dt (tempo)) duration)) 1))
      (unless (s:dirty *game*) (setf (s:dirty *game*) :pose)))))

(defun point-data (p)
  (vector (/ (- (car p) 500) 1000) (/ (- (cdr p) 312.5) 1000)))

(defun pose-state ()
  (let* ((w *work*) (actor (actor-at)) (info (rig-info)) (joint (joint w))
         (points (pose:projected-joints actor))
         (reach (lge2/studio/recipes:reach-enabled-p))
         (bend (pose::bend)) (d (when (pose:dragging-p) (gesture w)))
         (goal (and d (pose::stroke-goal d)))
         (angle (- (nth-value 3 (position-of actor)) (aref (camera w) 3))))
    (multiple-value-bind (at rows rotation) (ui:track-values (node))
      (object "names" (field info "joints") "parents" (field info "parents")
              "joint" joint "points" (map 'vector #'point-data points)
              "phase" (property actor "phase") "time" (ui:stamp (property actor "phase"))
              "clip" (aref (field info "clips") (property actor "clip"))
              "rate" (tempo) "playing" (flag *preview-clip*) "original" (flag (original w))
              "rotation" rotation "keyed" (flag at)
              "keys" (map 'vector (lambda (row) (aref row 2)) rows)
              "parts" (field info "parts") "review" (review w)
              "reach" (flag reach) "bend" (or bend -1)
              "elbows" (when reach
                         (map 'vector (lambda (pair) (vector (car pair) (cdr pair)))
                              (lge2/studio/reach:bends joint)))
              "handles" (when bend
                          (coerce (loop for (name x y) in (pose::axis-directions angle (aref (camera w) 4))
                                        when (>= (+ (* x x) (* y y)) .02)
                                          collect (vector name x y)) 'vector))
              "goal" (when goal (point-data goal))
              "limited" (flag (and d (pose::stroke-limited d)))))))
