(defpackage #:lisp-graphics/studio/transport
  (:use #:cl #:lisp-graphics/scene #:lisp-graphics/studio/model)
  (:local-nicknames (#:m #:lisp-graphics/studio/model) (#:s #:lisp-graphics/scene/display)
                    (#:doc #:lisp-graphics/scene/document) (#:rig #:lisp-graphics/scene/rig)
                    (#:r #:lisp-graphics/studio/replay) (#:c #:lisp-graphics/studio/core))
  (:documentation "Play a draft of a scene, record it and go back to any moment of it.")
  (:export #:begin #:step-run #:go-to #:scene-adapter))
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
    (setf (m::replay *work*) run (frames *work*) nil)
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

