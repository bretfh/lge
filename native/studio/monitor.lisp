(in-package #:lisp-graphics/studio/native)

(defun studio-runtime-name (path)
  (let* ((sc (find-scene (document *work*) (running)))
         (n (find path (field sc "nodes") :key #'identity-of :test #'equal)))
    (if n (label-of n) path)))

(defun studio-amount (actor key) (field (doc:actor-state actor) key 0))
(defun studio-gate-track (a)
  (let ((amount (studio-amount a "amount")))
    (ui:column
     (list (ui:row (list (studio-icon :gate :violet)
                         (studio-text (studio-runtime-name (doc:actor-path a)) "strong body")
                         (studio-text (title "~D% open" (round (* 100 amount))) "tiny green" 81))
                   :height 26 :align :center :gap 6)
           (ui:surface
            (lambda ()
              (let ((w (ui:drawing-size)))
                (p:rect p:*surface* 0 0 w 6 (ui:ink :edge) 3)
                (when (plusp amount) (p:rect p:*surface* 0 0 (* w amount) 6 (ui:ink :success) 3))))
            :height 8)
           (studio-text (title "Speed ~A    /    ~,2F s to open" (json:stringify (property a "speed"))
                           (/ 1d0 (property a "speed"))) "tiny subtle"))
     :height 76 :gap 5)))

(defun studio-switch-row (a)
  (let ((id (doc:actor-path a)) (on (plusp (studio-amount a "enabled"))))
    (ui:row
     (list (studio-icon :switch (if on :success :warn))
           (studio-text (studio-runtime-name id) "body")
           (studio-text (if on "On" "Off") (if on "tiny green" "tiny subtle") 34)
           (ui:button (if (paused *work*) "Paused" "Trigger") :id (title "trigger-~A" id) :on-activate :studio-trigger :value id
                      :disabled (paused *work*) :class (if (paused *work*) "flat" "link flat") :width 74 :height 29))
     :height 36 :align :center :gap 5)))

(defmethod ui:handle-action ((scene editor-scene) (verb (eql :studio-trigger)) event)
  (command "subject" "key" (ui:event-value event))
  (command "trigger"))

;; Keep a short, seekable list of state transitions. Read recorded values only,
;; never step the simulation from a view or duplicate the replay's world.
(defstruct studio-log run (seen 0) (last (object)) (tracks (object)) events)
(defgeneric observed-change (kind value)
  (:method ((kind (eql :gate)) value)
    (cond ((zerop value) "Closed") ((= value 1) "Opened")))
  (:method ((kind (eql :counter)) value) (title "Count ~D" value))
  (:method ((kind (eql :switch)) value) (if (= value 1) "On" "Off")))

(defun monitor-channels ()
  (loop with channels = '(("Gate" :gate "amount") ("Counter" :counter "count") ("Switch" :switch "enabled"))
        for actor in (doc:world-actors (s:live-world *game*))
        for channel = (assoc (doc:actor-kind actor) channels :test #'equal)
        when channel collect (cons (doc:actor-path actor) (rest channel))))

(defun observe-channel (log states tick path kind key)
  (let* ((actor (field states path))
         (value (if actor (field (field actor "state") key 0) 0))
         (old (field (studio-log-last log) path 0)))
    (when (eq kind :gate)
      (let ((track (or (field (studio-log-tracks log) path)
                       (setf (gethash path (studio-log-tracks log))
                             (make-array 64 :adjustable t :fill-pointer 1 :initial-element 0)))))
        (vector-push-extend value track)))
    (unless (= old value)
      (setf (gethash path (studio-log-last log)) value)
      (let ((change (observed-change kind value)))
        (when change
          (push (list tick (studio-runtime-name path) change) (studio-log-events log))
          (when (nthcdr 50 (studio-log-events log))
            (setf (cdr (nthcdr 49 (studio-log-events log))) nil)))))))

(defun studio-events (host run)
  (let* ((id "studio/log") (log (ui:control-state host id)))
    (unless (and log (eq run (studio-log-run log)))
      (setf log (make-studio-log :run run) (ui:control-state host id) log))
    (when (< (studio-log-seen log) (r:duration run))
      (loop with channels = (monitor-channels)
            for tick from (1+ (studio-log-seen log)) to (r:duration run)
            for observation = (and channels (field (r:sample run tick) "observation"))
            for states = (and observation (field observation "actors")) do
              (dolist (channel channels) (apply #'observe-channel log states tick channel))
              (setf (studio-log-seen log) tick)))
    (studio-log-events log)))

(defmethod ui:handle-action ((scene editor-scene) (verb (eql :studio-jump)) event)
  (unless (paused *work*) (command "pause"))
  (command "seek" "value" (ui:event-value event)))

(defun studio-event-row (event index run)
  (destructuring-bind (tick name result) event
    (ui:button
     (ui:row (list (studio-text (title "#~D" tick) "tiny accent" 52)
                   (studio-text name "body")
                   (studio-text result (if (<= tick (r:cursor run)) "tiny green" "tiny subtle") 64))
             :align :center :height 32)
     :id (title "jump-~D" index) :accessible-name (title "Go to tick ~D, ~A ~A" tick name result)
     :on-activate :studio-jump :value tick :width :grow :height 32
     :style (if (= tick (r:cursor run)) :selected :item) :class "flat")))

(defun studio-monitor (app)
  (let* ((run (recording)) (world (s:live-world *game*)) (actors (doc:world-actors world))
         (events (studio-events app run)))
    (flet ((of-kind (kind) (remove kind actors :key #'doc:actor-kind :test-not #'equal)))
      (ui:column
       (list
        (studio-heading "Playtest" (studio-text (title "~,2F s" (doc:world-clock world)) "body green" 84))
        (studio-text (title "~A   /   ~A" (if (dirty-p) "Unsaved draft" "Saved scene")
                        (subseq (field (r:describe-run run) "revision") 0 8)) "tiny subtle")
        (studio-rule)
        (ui:box
         (append
          (when (of-kind "Switch")
            (append (list (studio-heading "Switches"))
                    (mapcar #'studio-switch-row (of-kind "Switch"))
                    (list (studio-text "Trigger bypasses player distance." "tiny subtle") (studio-rule))))
          (when (of-kind "Gate")
            (append (list (studio-heading "Gate travel")) (mapcar #'studio-gate-track (of-kind "Gate")) (list (studio-rule))))
          (loop for a in (of-kind "Counter")
                collect (ui:row (list (studio-icon :counter :accent)
                                       (studio-text (studio-runtime-name (doc:actor-path a)) "body strong")
                                       (studio-text (title "~D / ~D" (studio-amount a "count") (property a "goal")) "green strong" 62))
                                 :gap 6 :height 40 :class "well" :padding 7 :align :center))
          (list (studio-heading "Events") (studio-text "Select an event to pause at its tick." "tiny subtle"))
          (if events (loop for event in events for i from 0 collect (studio-event-row event i run))
              (list (studio-text (if (monitor-channels) "No state changes yet" "No switches, gates or counters") "subtle body"))))
         :id "monitor" :height :grow :width :grow
         :style '(:overflow "scroll" :flex-direction "column" :gap "6px" :padding "0 8px 0 0"))
        (studio-rule)
        (studio-text "Stop returns to the editable scene." "tiny subtle"))
       :height :grow :width 308 :class "panel" :padding 14 :gap 6))))

(defun studio-track (actor color log run)
  (let* ((path (doc:actor-path actor)) (track (field (studio-log-tracks log) path))
         (total (max 1 (r:duration run))) (now (r:cursor run)))
    (ui:row
     (list
      (studio-icon :dot color 16) (studio-text (studio-runtime-name path) "tiny strong" 98)
      (ui:surface
       (lambda ()
         (let ((s p:*surface*) (w (ui:drawing-size)) (color (ui:ink color)))
           (flet ((px (i) (* i (/ w total))) (py (i) (- 25 (* 21 (aref track i)))))
             (p:rect s 0 0 w 29 (ui:ink :base) 4)
             (loop for i from 1 below 10 do (p:line s (* w i .1) 0 (* w i .1) 29 (ui:ink :edge) 1))
             (when track
               (p:path s (loop for i from 0 below (length track)
                               collect (list (if (zerop i) :move :line) (px i) (py i))) :stroke color :weight 2)
               (p:line s (px now) 0 (px now) 29 (ui:ink :text) 2)
               (p:circle s (px now) (py now) 3.5 color)))))
       :id (title "travel/~A" path) :height 29 :on-pointer :studio-track
       :accessible-name (title "~A opening over recorded ticks" (studio-runtime-name path)))
      (studio-text (title "~3D%" (round (* 100 (studio-amount actor "amount")))) "tiny" 46))
     :align :center :height 30 :gap 6)))

(defun studio-tracks (app)
  (let ((run (recording)) (gates (loop for a in (doc:world-actors (s:live-world *game*))
                                       when (equal (doc:actor-kind a) "Gate") collect a)))
    (when (and gates (>= (nth-value 1 (ui:size app)) 740))
      (studio-events app run)
      (ui:column
       (loop for actor in gates for color in '(:warn :success)
             collect (studio-track actor color (ui:control-state app "studio/log") run))
       :gap 4 :class "bar" :padding 8 :height (+ 12 (* 34 (min 2 (length gates))))))))

(defmethod ui:handle-action ((scene editor-scene) (verb (eql :studio-track)) event)
  (let ((point (ui:event-value event)))
    (when (eq :down (first point))
      (let ((w (third (ui:bounds scene (ui:event-id event)))))
        (scrub (* (r:duration (recording)) (max 0 (min 1 (/ (second point) w)))) nil)))))
