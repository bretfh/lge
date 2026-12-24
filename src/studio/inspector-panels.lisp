(defpackage #:lisp-graphics/studio/inspector-panels
  (:use #:cl #:lisp-graphics/scene #:lisp-graphics/studio/model #:lisp-graphics/studio/page)
  (:local-nicknames (#:json #:com.inuoe.jzon) (#:r #:lisp-graphics/studio/replay)
                    (#:motion #:lisp-graphics/gl/motion))
  (:import-from #:lisp-graphics/studio/recipes #:source #:lookup #:uses)
  (:import-from #:lisp-graphics/studio/takes #:current #:player-tick #:take-poses #:player-take
                #:take-run #:active-stage #:player-joint #:player-reference #:poses #:take-list #:take-name)
  (:import-from #:spinneret #:with-html-string)
  (:export #:recipe-inspector #:take-inspector #:timeline))
(in-package #:lisp-graphics/studio/inspector-panels)

(defun recipe-inspector ()
  "Write controls for the selected shared mesh into the current Spinneret output stream."
  (let* ((asset (field (source) "asset")) (recipe (field asset "recipe"))
         (id (field recipe "operation")) (op (lookup id)) (values (field recipe "parameters"))
         (artifact (field asset "artifact")) (source-id (or (field (node) "source") (scene-id *work*)))
         (same (and op (eql (field op "version") (field recipe "version"))
                    (equal (field asset "implementation") (field op "implementation")))))
    (spinneret:with-html
      (:h3 "Shared recipe")
      (:p (format nil "~A / v~D / ~D direct uses" id (field recipe "version") (uses source-id)))
      (:p (format nil "~D vertices / ~D triangles / ~D colliders"
                  (/ (length (field artifact "positions")) 3)
                  (/ (length (field artifact "indices")) 3) (length (field artifact "colliders"))))
      (cond
        (same
         (:p "Changes rebuild every instance. Undo restores the previous mesh.")
         (loop for spec across (field op "fields") for name = (field spec "name") do
           (:label (field spec "label")
             (:input :type "number" :data-edit "parameter" :data-key name
                     :min (json:stringify (field spec "min")) :max (json:stringify (field spec "max"))
                     :step (if (equal "integer" (field spec "type")) "1" "any")
                     :value (json:stringify (field values name)))
             (:small (field spec "unit")))))
        (op (:p "The provider changed. Rebuild explicitly to migrate the shared recipe."))
        (t (:p "Provider unavailable. The baked mesh and recipe are preserved.")))
      (when op (:button :id "rebuild" :data-act "rebuild"
                       (if same "Rebuild mesh" "Migrate and rebuild")))
      (:p :title (field asset "revision") "Revision "
          (subseq (field asset "revision") 0 (min 16 (length (field asset "revision"))))))))

(defun timeline ()
  "Draw an indexed timeline. Each step retains its own elapsed time."
  (let* ((player (current)) (i (player-tick player)) (n (length (take-poses (player-take player)))))
    (with-html-string
      (:b "Capture")
      (button "previous" "Back" :disabled (= i 1))
      (:input :type "range" :min 1 :max n :step 1 :value i :id "seek" :data-edit "seek" :aria-label "Recorded tick")
      (:code (format nil "~D / ~D" i n))
      (button "latest" "End" :disabled (= i n))
      (button "orbit" "Orbit <" :key "left") (button "orbit" ">" :key "right"))))

(defun take-inspector ()
  "Show selected local channels, controller changes, source layers and gameplay clocks."
  (let* ((p (current)) (take (player-take p)) (tick (player-tick p))
         (row (r:sample (take-run take) tick)) (obs (field row "observation"))
         (stage (active-stage p)) (at (* (player-joint p) motion:+joint-floats+))
         (pose (cdr stage)) (ref (assoc (player-reference p) (poses p) :test #'equal))
         (end (cdr (or ref (car (last (poses p)))))))
    (with-html-string
      (:h3 "Recorded motion")
      (:label "Scenario" (:select :data-edit "take" (options (loop for (name) in (take-list) collect (cons name name))
                                                             (take-name take))))
      (profile-panel (take-run take) row)
      (:label "Stage" (:select :data-edit "stage" (options (loop for (name) in (poses p) collect (cons name name))
                                                            (car stage))))
      (:label "Compare" (:select :data-edit "reference-stage"
                          (options (cons '("" . "Off") (loop for (name) in (poses p) collect (cons name name)))
                                   (or (player-reference p) ""))))
      (when ref (:p "Left / blue   " (car stage) (:br) "Right / amber   " (car ref)))
      (:label "Joint" (:select :data-edit "watch-joint"
                        (options (loop for name across (field (rig-info) "joints") for j from 0 collect (cons j name))
                                 (player-joint p))))
      (:p "Local pose / fixed placement")
      (:pre (format nil "T  ~{~,4F ~}~%Q  ~{~,4F ~}~%S  ~{~,4F ~}~%Max delta to ~A  ~,5F"
                    (coerce (subseq pose at (+ at 3)) 'list) (coerce (subseq pose (+ at 3) (+ at 7)) 'list)
                    (coerce (subseq pose (+ at 7) (+ at 10)) 'list)
                    (if ref "right" "final")
                    (loop for j from at below (+ at 10) maximize (abs (- (aref pose j) (aref end j))))))
      (:h3 "Source layers")
      (loop for layer across (field obs "stages" #()) when (field layer "seconds") do
        (:p (:b (field layer "name"))
            (format nil "  ~,3F s / ~,1F% / weight ~,3F" (field layer "seconds")
                    (* 100 (field layer "phase")) (field layer "weight"))))
      (:h3 "Gameplay")
      (:p (format nil "Step ~,2F ms / measured ~D us" (* 1000 (field row "seconds")) (field row "micros")))
      (:pre (com.inuoe.jzon:stringify (field row "input")))
      (loop for key in '("clock" "beat" "x" "z" "height" "hp" "opponentHp") when (field obs key) do
        (:div key "   " (format nil "~,4F" (field obs key))))
      (:p "Skin pose only. Cloth and trail results are recorded separately."))))
