(defpackage #:lisp-graphics/scene/sound
  (:use #:cl #:lisp-graphics/scene/document #:lisp-graphics/scene/play)
  (:import-from #:lisp-graphics/scene/consumer #:muffled)
  (:local-nicknames (#:resource #:lisp-graphics/resource) (#:score #:lisp-graphics/score))
  (:documentation "Sounds and scores placed in a scene.")
  (:export #:playing-sounds #:sound-seconds))
(in-package #:lisp-graphics/scene/sound)

(defun sound-of (actor)
  (let* ((name (property actor "sound")) (resource (and (string/= name "") (ignore-errors (resource:named name)))))
    (when (and resource (member :sound (resource:makes (resource:name resource)))) (resource:name resource))))
(defvar *lengths* (make-hash-table :test 'equal))
(defun sound-seconds (name)
  "How long the resource NAME sounds."
  (let ((file (namestring (resource:as name :sound))) (revision (resource:revision name)))
    (rest (if (equal revision (first (gethash file *lengths*))) (gethash file *lengths*)
              (setf (gethash file *lengths*) (cons revision (/ (length (score:read-wav file)) 2 score:+rate+)))))))

(defun sound-on (actor) (oddp (+ (property actor "on") (state actor "enabled"))))
(defun sound-step (actor seconds)
  (let ((name (and (sound-on actor) (sound-of actor))))
    (when name
      (let* ((from (state actor "time")) (to (+ from seconds)) (score (and (eq :score (resource:kind (resource:named name))) (actor-target actor) name)))
        (setf (state actor "time") to)
        (when score
          (dolist (cue (score:passed score (if (zerop from) -1/1000000 from) to))
            (when (or (equal "" (property actor "cue")) (equal cue (property actor "cue"))) (signal-target actor))))
        (when (and (zerop (property actor "loop")) (>= to (sound-seconds name))) (setf (state actor "enabled") (property actor "on")))))))
(defun sound-toggle (actor) (setf (state actor "enabled") (- 1 (state actor "enabled")) (state actor "time") 0))

(register-kind "Sound" '(("sound" "" nil nil "sound") ("gain" 1 0 4) ("radius" 4 .1d0 200) ("on" 1 0 1 "integer") ("loop" 1 0 1 "integer") ("cue" "" nil nil "text"))
  :step 'sound-step :receive 'sound-toggle
  :documentation "Plays a sound or a score from where it stands. Events start and stop it, and a score's cues activate the chosen receiver."
  :field-units '(("radius" . "scene units"))
  :field-help '(("sound" . "The sound or score to play.") ("gain" . "How loud it is.") ("radius" . "How far away it is still at full volume.")
                ("on" . "Set to 1 to start with the scene, or 0 to wait for an event.") ("loop" . "Set to 1 to play it again and again.")
                ("cue" . "Only this cue activates the receiver. Leave it empty for every cue.")))

(defun playing-sounds (world)
  "What WORLD sounds like now, as lists of an actor path, a resource, its position, gain and radius."
  (loop for actor in (world-actors world)
        for name = (and (equal "Sound" (actor-kind actor)) (plusp (world-clock world)) (sound-on actor) (sound-of actor))
        when name collect (multiple-value-bind (x y z) (position-of actor)
                            (list (actor-path actor) name (list x y z) (* (property actor "gain") (muffled world actor)) (property actor "radius")))))
