(defpackage #:lisp-graphics/studio/inspector
  (:use #:cl #:lisp-graphics/scene #:lisp-graphics/studio/model #:lisp-graphics/studio/page)
  (:import-from #:spinneret #:with-html #:with-html-string)
  (:local-nicknames (#:s #:lisp-graphics/scene/display) (#:doc #:lisp-graphics/scene/document)
                    (#:json #:com.inuoe.jzon) (#:r #:lisp-graphics/studio/replay))
  (:export #:render #:runtime #:stamp #:rig-p #:track-values))
(in-package #:lisp-graphics/studio/inspector)

(defun rig-p ()
  "True when the Inspector can edit a registered figure in the active scene."
  (lisp-graphics/studio/pose:available-p))
(defun numbered (key &optional none)
  (append (when none (list (cons -1 "None")))
          (loop for v across (field (rig-info) key) for i from 0 collect (cons i v))))
(defun menu (title action entries value &optional key)
  (with-html
    (:label title
      (:select :id action :data-edit action :data-key key (options entries value)))))

(defun property-row (n row)
  (destructuring-bind (key default &optional min max format) (coerce row 'list)
    (unless (equal format "joint-keys")
      (let ((v (value n key)))
        (with-html
          (:label :class (concatenate 'string "axis-" key)
                  :title (lisp-graphics/studio/guide:field-tip (kind n) row)
            (cond ((equal key "yaw") "Yaw (deg)")
                  ((equal key "moveClip") "Move clip")
                  (t (string-capitalize key)))
            (cond
              ((and (rig-p) (equal key "moveClip"))
               (:select :data-edit "property" :data-key key (options (numbered "clips" t) v)))
              ((or (and (rig-p) (equal key "clip")) (equal key "solid"))
               (:select :data-edit "property" :data-key key
                 (options (if (equal key "clip") (numbered "clips") '((1 . "Yes") (0 . "No"))) v)))
              ((numberp default)
               (:input :type "number" :value (number-text v) :min (number-text min) :max (number-text max)
                       :step (if (equal format "integer") "1" "any") :data-edit "property" :data-key key))
              (t (:input :type "color" :value v :data-edit "property" :data-key key)))
            (when (field (props n) key)
              (button "revert" (glyph #x21b6) :key key :title "Revert value"))))))))

(defun track-values (n)
  "Return the current correction key, ordered joint keys and interpolated
rotation vector in degrees. Missing endpoints have zero correction."
  (let* ((clip (value n "clip")) (phase (value n "phase")) (joint (joint *work*))
         (keys (value n "keys")) (at (choice keys clip joint phase))
         (rows (sort (loop for row across keys when (and (= clip (aref row 0)) (= joint (aref row 1)))
                           collect row) #'< :key (lambda (k) (aref k 2))))
         (a (or (find-if (lambda (row) (<= (aref row 2) phase)) rows :from-end t) #(0 0 0 0 0 0)))
         (b (or (find-if (lambda (row) (>= (aref row 2) phase)) rows) #(0 0 1 0 0 0)))
         (span (- (aref b 2) (aref a 2))) (mix (if (zerop span) 0 (/ (- phase (aref a 2)) span))))
    (values at rows
            (map 'vector (lambda (i) (+ (* (- 1 mix) (aref a i)) (* mix (aref b i)))) '(3 4 5)))))

(defun track-tools (n)
  (multiple-value-bind (at rows rotation) (track-values n)
    (with-html
      (:h3 "Pose correction")
      (menu "Joint" "joint" (numbered "joints") (joint *work*))
      (when (lisp-graphics/studio/recipes:reach-enabled-p)
        (let ((choices (lisp-graphics/studio/reach:bends (joint *work*))))
          (when choices
            (with-html
              (:h3 "Wrist reach")
              (:p "In Pose, click the wrist and Ctrl-click the elbow. Or choose the elbow and upper arm below.")
              (:label "Elbow" (:select :id "bend" :data-edit "bend"
                               (:option :value "" "Select chain")
                               (options choices (gethash (joint *work*) (elbows *work*)))))
              (:p "Wrist offset / X, Y, Z in model units")
              (:div :class "rotation"
                (dolist (id '("dx" "dy" "dz"))
                  (:input :id id :type "number" :step "any" :value "0")))
              (button "reach" "Solve and key arm")
              (:h3 "Joint rotation")))))
      (:p "Local rotation vector / X, Y, Z in degrees")
      (:div :class "rotation"
        (loop for id in '("rx" "ry" "rz") for v across rotation do
          (:input :id id :type "number" :min "-180" :max "180" :step "any"
                  :value (format nil "~,3F" v))))
      (button "key" (if at "Update key" "Add key"))
      (when at (button "unkey" "Delete key"))
      (:div :class "keys"
        (dolist (row rows)
          (button "jump" (format nil "~A ~,3F" (glyph #x25c6) (aref row 2))
                  :key (number-text (aref row 2)))))
      (when (and (field n "source") (field (props n) "keys"))
        (button "revert" "Revert track overrides" :key "keys")))))

(defun review-tools ()
  (let ((info (rig-info)))
    (destructuring-bind (part weight only) (coerce (review *work*) 'list)
      (with-html
        (:h3 "Mesh review")
        (menu "Part" "part" (numbered "parts" t) part)
        (menu "Weights" "weights" (numbered "joints" t) weight)
        (when (>= part 0) (button "isolate" (if (zerop only) "Isolate selected part" "Show all parts")))
        (when (>= weight 0)
          (let ((parent (aref (field info "parents") weight)))
            (:p "Parent / " (if (minusp parent) "Root" (aref (field info "joints") parent)))))
        (:p (format nil "~D parts / ~D joints / ~D clips"
                    (length (field info "parts")) (length (field info "joints")) (length (field info "clips"))))
        (:p "Revision " (field info "revision"))))))

(defun stamp (phase)
  "Format normalized PHASE as elapsed and total seconds for the selected clip."
  (let ((duration (aref (field (rig-info) "durations") (value (node) "clip"))))
    (format nil "~,3F / ~,2F s" (* phase duration) duration)))

(defun timeline ()
  (let ((phase (value (node) "phase")))
    (with-html-string
      (button "compare" (if (original *work*) "Original" "Corrected")
              :active (original *work*) :title "Toggle source poses for both figures")
      (:b (aref (field (rig-info) "clips") (value (node) "clip")))
      (:input :id "phase" :type "range" :min "0" :max "1" :step "0.001" :value (number-text phase)
              :data-edit "property" :data-key "phase")
      (:small :id "stamp" (stamp phase)))))

(defun runtime ()
  "Summarize the selected live actor's properties and state with elapsed simulation time."
  (let ((a (actor-at (subject *work*))))
    (with-html-string
      (format nil "~,2F s~%~A~%~A" (doc:world-clock (s:live-world *game*))
              (json:stringify (actor-properties a) :pretty t)
              (json:stringify (actor-state a) :pretty t)))))

(defun playback ()
  (let* ((run (lisp-graphics/studio/model::replay *work*)) (i (r:cursor run)) (n (r:duration run)))
    (with-html-string
      (:b (string-capitalize (r:capability run)))
      (button "previous" "Back" :disabled (zerop i) :title "Reconstruct the preceding recorded tick")
      (:input :type "range" :min 0 :max n :step 1 :value i :id "seek" :data-edit "seek"
              :aria-label "Recorded tick")
      (:code (format nil "~D / ~D" i n))
      (button "latest" "Live" :disabled (= i n) :title "Return to the last recorded tick")
      (button "orbit" "Orbit <" :key "left") (button "orbit" ">" :key "right")
      (when (lisp-graphics/scene/rig:figures (s:live-world *game*))
        (button "fixed" (if (s:original *game*) "Source" "Corrected")
                :title "Compare correction keys at the same simulation tick")))))

(defun live-inspector ()
  (let ((a (actor-at (subject *work*))))
    (with-html-string
      (:b (kind-name (actor-kind a))) (:p (actor-path a))
      (when (member-of (actor-kind a) '("Switch" "Gate")) (button "trigger" "Trigger"))
      (:h3 "Runtime") (:pre :id "runtime" (:raw (runtime)))
      (when (paused *work*)
        (let* ((run (lisp-graphics/studio/model::replay *work*))
               (row (and (plusp (r:cursor run)) (r:sample run))))
          (when row
            (profile-panel run row)
            (:h3 "Recorded tick")
            (:p (format nil "~,2F ms step / ~D us elapsed / ~D B allocated"
                        (* 1000 (field row "seconds")) (field row "micros") (field row "allocated")))
            (:pre (json:stringify (field row "input")))
            (:pre (json:stringify (field (field (field row "observation") "actors") (subject *work*)) :pretty t)))
          (when (r::run-fallback run) (:p (r::run-fallback run))))))))

(defun parent-options (n)
  (loop with excluded = (branch (identity-of n))
        for p across (nodes) unless (member p excluded) collect (cons (identity-of p) (label-of p))))

(defun target-options (n)
  (cons (cons "" "Unconnected")
        (loop for p across (nodes)
              when (and (not (eq n p)) (doc:kind-receive (doc:kind-of (kind p))))
                collect (cons (identity-of p) (label-of p)))))

(defun inspector ()
  (let* ((n (node)) (type (kind n)) (src (field n "source"))
         (schema (field (catalogue) type)))
    (with-html-string
      (:b (if src (format nil "~A instance" (label-of (find-scene (document *work*) src)))
              (kind-name type)))
      (:p (label-of (active)) " / " (label-of n))
      (:label "Name" (:input :maxlength 100 :value (label-of n) :data-edit "name"))
      (when src (button "open" "Edit shared scene" :key src))
      (when (field n "parent")
        (menu "Parent" "parent"
              (parent-options n)
              (field n "parent")))
      (loop for row across schema for i from 0 do
        (when (zerop i) (:h3 "Transform"))
        (when (= i 4) (:h3 (kind-name type)))
        (property-row n row))
      (when src (:p "Revert a value to inherit it from the shared scene."))
      (when (equal type "Mesh") (lisp-graphics/studio/inspector-panels:recipe-inspector))
      (when (rig-p) (track-tools n) (review-tools))
      (when (member-of type '("Gate" "Switch"))
        (:h3 "Events")
        (menu (if (equal type "Gate") "Opened" "Activated") "target"
              (target-options n)
              (field n "target" ""))))))

(defun render (&optional focus)
  "Return the workspace, Inspector and timeline fragments as one browser response."
  (let ((out (draw focus)) (context (lisp-graphics/studio/core:context (writer *work*))))
    (setf (gethash "scene" context) (scene-id *work*) (gethash "node" context) (selected *work*)
          (gethash "context" out) context
          (gethash "inspector" out) (cond ((lisp-graphics/studio/model::motion *work*) (lisp-graphics/studio/inspector-panels:take-inspector))
                                        ((run-id *work*) (live-inspector)) (t (inspector)))
          (gethash "timeline" out) (cond ((lisp-graphics/studio/model::motion *work*) (lisp-graphics/studio/inspector-panels:timeline))
                                        ((paused *work*) (playback)) ((rig-p) (timeline)) (t ""))
          (gethash "rig" out) (if (or (paused *work*) (rig-p)) 1 0))
    out))
