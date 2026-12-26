(defpackage #:lisp-graphics/studio/takes
  (:use #:cl #:lisp-graphics/scene #:lisp-graphics/studio/model)
  (:local-nicknames (#:m #:lisp-graphics/studio/model) (#:s #:lisp-graphics/scene/display)
                    (#:r #:lisp-graphics/studio/replay)
                    (#:motion #:lisp-graphics/gl/motion) (#:skin #:lisp-graphics/gl/skin))
  (:documentation "Read-only pose inspection. A trusted adapter registers captures for the installed rig.")
  (:export #:register-take #:show #:command #:take-list))
(in-package #:lisp-graphics/studio/takes)

(defstruct take name run poses scale height joint rig)
(defstruct player take (tick 1) stage joint reference)
(defmethod print-object ((player player) stream)
  (print-unreadable-object (player stream :type t)
    (format stream "~A at ~D" (take-name (player-take player)) (player-tick player))))
(defun current () (m::motion *work*))
(defvar *takes* nil)

(defun take-list ()
  "Return registered capture names paired with their takes in registration order."
  *takes*)

(defun revision-info (revision) (find revision (figure-infos) :key (lambda (info) (field info "revision")) :test #'equal))
(defun register-take (run frames revision &key (scale 1) (height 0) joint)
  "Register a finished recording before opening Studio. FRAMES supplies an
ordered alist of (stage-name . local-TRS-buffer) per tick. Buffers contain
ten single floats per joint in the loaded rig's order, quaternion XYZW.
Pass the rig REVISION from RIG-INFO. SCALE and HEIGHT frame the isolated pose."
  (let* ((info (revision-info revision)) (name (field (r:describe-run run) "scenario"))
         (joints (field info "joints")) (size (* motion:+joint-floats+ (length joints))))
    (unless (and info (equal revision (field info "revision")) (<= 1 (length frames))
                 (= (length frames) (r:duration run)) (not (assoc name (take-list) :test #'equal))
                 (every (lambda (row) (and row (every (lambda (entry)
                                                         (and (stringp (car entry))
                                                              (typep (cdr entry) '(simple-array single-float (*)))
                                                              (= (length (cdr entry)) size))) row))) frames))
      (error "Incompatible recording, duplicate name or missing pose"))
    (setf *takes*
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
         (kind (field (revision-info (take-rig take)) "kind")) (yaw (aref (s:camera *game*) 3)))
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
         (skeleton (skin:skeleton-named (field (revision-info (take-rig (player-take player))) "kind")))
         (other (assoc (player-reference player) (poses player) :test #'equal)))
    (unless other (setf (player-reference player) nil))
    (flet ((palette (pose)
             (motion:pose-palette skeleton pose
               (make-array (* 16 (skin:joint-count skeleton)) :element-type 'single-float))))
      (let ((left (palette (cdr stage))) (right (when other (palette (cdr other)))))
        (setf (player-stage player) (car stage)
              (s:live-world *game*) (preview-world player)
              (s:original *game*) (lambda (a) (if (equal "reference" (actor-path a)) right left))
              (s:dirty *game*) t)))))

(defun show (&optional name)
  "Enter pose inspection. Use the registered take NAME, defaulting to the first."
  (let* ((take (cdr (if name (assoc name (take-list) :test #'equal) (first (take-list)))))
         (id "performer"))
    (unless (and take (revision-info (take-rig take))) (error "Recording unavailable"))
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
         (unless (and (integerp j) (<= 0 j) (< j (length (field (figure-info) "joints")))) (error "No such joint"))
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
