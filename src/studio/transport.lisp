(defpackage #:lisp-graphics/studio/transport
  (:use #:cl #:lisp-graphics/scene #:lisp-graphics/studio/model)
  (:local-nicknames (#:m #:lisp-graphics/studio/model) (#:s #:lisp-graphics/scene/display)
                    (#:doc #:lisp-graphics/scene/document) (#:rig #:lisp-graphics/scene/rig)
                    (#:r #:lisp-graphics/studio/replay) (#:c #:lisp-graphics/studio/core))
  (:documentation "Studio's scene adapter and bounded receipts for same-origin viewport picks.")
  (:export #:begin #:observe #:step-run #:go-to #:resolve #:*palettes* #:scene-adapter))
(in-package #:lisp-graphics/studio/transport)

(defun snapshot (value)
  (typecase value
    (hash-table (let ((out (object)))
                  (maphash (lambda (k v) (setf (gethash k out) (snapshot v))) value) out))
    (string value)
    (vector (map 'vector #'snapshot value))
    (t value)))

(defun save-world (world)
  (cons (doc:world-clock world)
        (loop for a in (world-actors world)
              collect (cons (snapshot (actor-properties a)) (snapshot (actor-state a))))))

(defun restore-world (scene saved)
  (let ((world (s:live-world scene)))
    (setf (doc:world-clock world) (car saved))
    (loop for a in (world-actors world) for row in (cdr saved) do
      (setf (doc:actor-properties a) (snapshot (car row)) (doc:actor-state a) (snapshot (cdr row))))
    scene))

(defun observe-world (world)
  (let ((actors (object)))
    (dolist (a (world-actors world))
      (let ((row (object "state" (snapshot (actor-state a))
                         "transform" (coerce (multiple-value-list (position-of a)) 'vector))))
        (when (rig-of a)
          (let* ((info (rig-info (actor-kind a))) (clip (property a "clip")) (length (aref (field info "durations") clip))
                 (time (lisp-graphics/scene/animation:clip-time a world length)))
            (setf (gethash "clip" row) (aref (field info "clips") clip)
                  (gethash "seconds" row) time (gethash "phase" row) (/ time length))))
        (setf (gethash (actor-path a) actors) row)))
    (object "clock" (doc:world-clock world) "actors" actors)))

(defun scene-adapter (project scene)
  "Capture the draft and drive the same WORLD-SCENE as a standalone application.
The editor borrows its world while keeping selection and camera on the presenter."
  (let ((factory (project-factory project :scene scene)))
    (r:make-adapter scene (format nil "scene/2/~:[plain~;~:*~{~A~^+~}~]" (mapcar #'rig::rig-revision (rigs)))
      (lambda (seed) (declare (ignore seed)) (funcall factory))
      (lambda (root dt input)
        (let ((path (field input "trigger")))
          (setf (s:held-keys root) (coerce (field input "keys" #()) 'list))
          (lisp-graphics/run/trace:span ("Simulation")
            (lisp-graphics/core:drive root
              :events (when path (list (list :trigger (unless (equal path "") path))))
              :seconds (when (plusp dt) dt)))))
      (lambda (root)
        (lisp-graphics/run/trace:span ("Observation") (observe-world (s:live-world root))))
      :state #'s:live-world
      :save (lambda (root) (save-world (s:live-world root)))
      :restore (lambda (saved) (restore-world (funcall factory) saved)))))

(defun begin (id)
  "Start a new isolated preview for scene ID at the active draft revision."
  (let ((run (r:start (scene-adapter (document *work*) id) (c:head (writer *work*)))))
    (setf (m::replay *work*) run (m::samples *work*) nil)
    (install (r:state run) t)
    (setf (s:review *game*) (vector -1 -1 0))))

(defun go-to (tick)
  "Inspect a recorded tick without moving the camera or truncating later input."
  (let ((run (m::replay *work*)))
    (unless (paused *work*) (error "Pause before seeking"))
    (r:seek run tick)
    (setf (s:live-world *game*) (r:state run) (s:held-keys *game*) nil (s:dirty *game*) t)))

(defun step-run (work game dt &optional event)
  "Record one simulation interval or one explicit interaction at the tail."
  (let ((run (m::replay work)))
    (if (< (r:cursor run) (r:duration run))
        (if event (error "Go to Live before interacting with the game")
            (go-to (1+ (r:cursor run))))
        (progn
          (r:append-step run dt (if event (object "trigger" event)
                                    (object "keys" (coerce (s:held-keys game) 'vector))))
          (setf (s:dirty game) (or (s:dirty game) (not (s:playing game))))
          (when (>= (r:duration run) (r::run-limit run))
            (setf (s:playing game) nil (paused work) t (s:dirty game) t))))))

(defstruct receipt id world run tick head camera original selection review rigs palettes)
(defvar *palettes* nil "Displayed skin matrices by actor path during a validated pick.")

(defun capture (work game)
  (let* ((run (m::replay work))
         (row (make-receipt :id (c::token) :world (sb-ext:make-weak-pointer (s:live-world game))
                            :run (and run (r::run-id run)) :tick (and run (r:cursor run))
                            :head (c:head (writer work)) :camera (copy-seq (s:camera game))
                            :original (s:original game) :selection (s:selection game)
                            :review (copy-seq (s:review game)) :rigs s:*rigs*)))
    (push row (m::samples work))
    (let ((last (nthcdr 31 (m::samples work)))) (when last (setf (cdr last) nil)))
    (receipt-id row)))

(defun observe (work game action value)
  "Scene-lock callback. Record input and the exact skin buffers used by the wire encoder."
  (ecase action
    (:advance (step-run work game value))
    (:trigger (step-run work game 0 ""))
    (:sample (capture work game))
    (:palette (push (cons (car value) (copy-seq (cdr value)))
                    (receipt-palettes (first (m::samples work)))))))

(defun expired ()
  (c::reject "expired-frame" "frame" "The viewport changed. Wait for the image to settle and pick again."))

(defun recover (work id)
  (or (find id (m::samples work) :key #'receipt-id :test #'equal) (expired)))

(defun resolve (work game frame)
  "Validate camera, placements, revision and simulation tick before resolving
the exact Float32 palette pair displayed by each actor. Never guess on expiry."
  (unless (hash-table-p frame) (expired))
  (let* ((id (field frame "objects")) (row (recover work id)) (run (m::replay work))
         (world (s:live-world game)))
    (unless (and (equal id (field frame "camera")) (equal id (field frame "surfaces"))
                 (eq world (sb-ext:weak-pointer-value (receipt-world row)))
                 (equal (receipt-tick row) (and run (r:cursor run)))
                 (equal (receipt-run row) (and run (r::run-id run)))
                 (equal (receipt-head row) (c:head (writer work)))
                 (equalp (receipt-camera row) (s:camera game))
                 (equalp (receipt-review row) (s:review game))
                 (equal (receipt-selection row) (s:selection game))
                 (eql (receipt-original row) (s:original game)) (equal s:*rigs* (receipt-rigs row)))
      (expired))
    (loop for rig in (rig:rigs-in world) for kind = (rig:rig-kind rig)
          for pair = (field frame (concatenate 'string "pose/" kind))
          for mix = (and (hash-table-p pair) (field pair "mix"))
          for new = (cdr (assoc kind (receipt-palettes row) :test #'equal))
          do (unless (and new (equal id (field frame kind)) (realp mix) (<= 0 mix 1)
                          (equal id (field pair "to"))) (expired))
          append
          (rig:split-palette rig world
                (if (= mix 1) new
                    (let* ((prior (recover work (field pair "from")))
                           (old (cdr (assoc kind (receipt-palettes prior) :test #'equal))))
                      (unless (and old (equal (receipt-rigs prior) s:*rigs*) (= (length old) (length new))) (expired))
                      (let ((out (copy-seq old)))
                        (loop for i below (length out) do
                          (setf (aref out i)
                                (float (+ (* (aref old i) (- 1d0 mix)) (* (aref new i) (float mix 1d0))) 1f0)))
                        out)))))))
