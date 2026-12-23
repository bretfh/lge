(defpackage #:lge2/studio/takes
  (:use #:cl #:lge2/scene #:lge2/studio/model #:lge2/studio/page)
  (:local-nicknames (#:m #:lge2/studio/model) (#:s #:lge2/scene/display)
                    (#:page #:lge2/studio/page) (#:r #:lge2/studio/replay)
                    (#:motion #:lge2/gl/motion) (#:skin #:lge2/gl/skin))
  (:import-from #:spinneret #:with-html #:with-html-string)
  (:documentation "Read-only pose inspection. A trusted adapter registers captures for the installed rig.")
  (:export #:register-take #:show #:command #:inspector #:timeline))
(in-package #:lge2/studio/takes)

(defstruct take name run poses scale height joint rig)
(defstruct player take (tick 1) stage joint reference)
(defmethod print-object ((player player) stream)
  (print-unreadable-object (player stream :type t)
    (format stream "~A at ~D" (take-name (player-take player)) (player-tick player))))
(defun current () (m::motion *work*))
(defun take-list () page::*takes*)

(defun register-take (run frames revision &key (scale 1) (height 0) joint)
  "Register a finished recording before opening Studio. FRAMES supplies an
ordered alist of (stage-name . local-TRS-buffer) per tick. Buffers contain
ten single floats per joint in the loaded rig's order, quaternion XYZW.
Pass the rig REVISION from RIG-INFO. SCALE and HEIGHT frame the isolated pose."
  (let* ((info (rig-info)) (name (field (r:describe-run run) "scenario"))
         (joints (field info "joints")) (size (* motion:+joint-floats+ (length joints))))
    (unless (and info (equal revision (field info "revision")) (<= 1 (length frames))
                 (= (length frames) (r:duration run)) (not (assoc name (take-list) :test #'equal))
                 (every (lambda (row) (and row (every (lambda (entry)
                                                         (and (stringp (car entry))
                                                              (typep (cdr entry) '(simple-array single-float (*)))
                                                              (= (length (cdr entry)) size))) row))) frames))
      (error "Incompatible recording, duplicate name or missing pose"))
    (setf page::*takes*
          (append (take-list)
                  (list (cons name (make-take :name name :run run :poses frames :rig revision
                                              :scale scale :height height
                                              :joint (or (position joint joints :test #'equal) 0))))))
    name))

(defun poses (player)
  (aref (take-poses (player-take player)) (1- (player-tick player))))

(defun active-stage (player)
  (or (assoc (player-stage player) (poses player) :test #'equal)
      (car (last (poses player)))))

(defun preview-world (player)
  (let* ((take (player-take player)) (pair (player-reference player))
         (kind (field (rig-info) "kind")) (yaw (aref (s:camera *game*) 3)))
    (flet ((figure (name side tint)
             (let ((props (object "scale" (take-scale take) "y" (take-height take) "colour" tint
                                  "x" (* side (cos yaw)) "z" (* (- side) (sin yaw)))))
               (object "id" name "name" name "type" kind "parent" "review" "props" props))))
      (let* ((root (object "id" "review" "type" "Group" "name" "Review" "props" (object)))
             (a (figure "performer" (if pair -1.32 0) "#9cc8ed"))
             (nodes (if pair (vector root a (figure "reference" 1.32 "#f8b87b")) (vector root a)))
             (scene (object "id" "pose" "name" "Pose" "nodes" nodes)))
        (instantiate (object "version" 1 "name" "Review" "entry" "pose" "scenes" (vector scene)))))))

(defun refresh (player)
  (let* ((stage (active-stage player))
         (skeleton (skin:skeleton-named (first lge2/scene/rig::*slots*)))
         (other (assoc (player-reference player) (poses player) :test #'equal)))
    (unless other (setf (player-reference player) nil))
    (flet ((palette (pose)
             (motion:pose-palette skeleton pose
               (make-array (* 16 (skin:joint-count skeleton)) :element-type 'single-float))))
      (let ((left (palette (cdr stage))) (right (when other (palette (cdr other)))))
        (setf (player-stage player) (car stage)
              (s:live-world *game*) (preview-world player)
              (s::fixed-palette *game*) (lambda (a) (if (equal "reference" (actor-path a)) right left))
              (s:dirty *game*) t)))))

(defun show (&optional name)
  "Enter pose inspection. Use the registered take NAME, defaulting to the first."
  (let* ((take (cdr (if name (assoc name (take-list) :test #'equal) (first (take-list)))))
         (id "performer") (info (rig-info)))
    (unless (and take (equal (take-rig take) (field info "revision"))) (error "Recording unavailable"))
    (let ((player (make-player :take take :joint (take-joint take) :tick (length (take-poses take)))))
      (setf (s:playing *game*) nil (s:held-keys *game*) nil (s:review *game*) (vector -1 -1 0)
            (s:selection *game*) id (s:camera *game*) (vector 0 0 5.4 -1.2 .16)
            (m::motion *work*) player (m::samples *work*) nil
            (run-id *work*) "pose" (paused *work*) t (subject *work*) id)
      (refresh player))))

(defun command (op value)
  "Scrub the captured poses or change the inspected joint. Never advance the game."
  (let* ((player (current)) (n (length (take-poses (player-take player)))) (i (player-tick player)))
    (cond
      ((equal op "take") (show value))
      ((equal op "orbit") (incf (aref (s:camera *game*) 3) (if (equal value "left") -.32 .32)))
      ((equal op "reference-stage")
       (setf (player-reference player) (unless (equal value "") value) (subject *work*) "performer"))
      ((equal op "stage")
       (unless (assoc value (poses player) :test #'equal) (error "No such stage"))
       (setf (player-stage player) value))
      ((equal op "watch-joint")
       (let ((j (num value)))
         (unless (and (integerp j) (<= 0 j) (< j (length (field (rig-info) "joints")))) (error "No such joint"))
         (setf (player-joint player) j)))
      ((equal op "zoom")
       (let ((cam (s:camera *game*)))
         (setf (aref cam 2) (max 1 (min 32 (* (aref cam 2) (exp (max -1 (min 1 (* .001 (num value)))))))))))
      (t
       (let ((to (cond ((equal op "previous") (max 1 (1- i))) ((equal op "step") (min n (1+ i)))
                       ((equal op "latest") n) ((equal op "seek") (num value)))))
         (unless (and (integerp to) (<= 1 to n)) (error "Choose a recorded tick or stop Motion"))
         (setf (player-tick player) to))))
    (refresh (current))))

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

(defun inspector ()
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
