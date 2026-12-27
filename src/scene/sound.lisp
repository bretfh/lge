(defpackage #:lisp-graphics/scene/sound
  (:use #:cl #:lisp-graphics/scene/document #:lisp-graphics/scene/play)
  (:import-from #:lisp-graphics/scene/consumer #:muffled)
  (:local-nicknames (#:resource #:lisp-graphics/resource) (#:score #:lisp-graphics/score))
  (:documentation "Sounds and scores placed in a scene.")
  (:export #:playing-sounds #:sound-seconds #:emitter-values))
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
(defun emitter-values (actor)
  "The effective gain and playback rate of a Sound. DRIVE names a parent property or simulation state."
  (let* ((parent (actor-parent actor)) (key (property actor "drive"))
         (input (when (and parent (plusp (length key))) (or (property parent key) (field (actor-state parent) key))))
         (value (if (realp input) input 0)))
    (values (max 0 (min 4 (+ (property actor "gain") (* value (property actor "gainBy")))))
            (max 1/4 (min 4 (+ (property actor "pitch") (* value (property actor "pitchBy"))))))))

(defun sound-step (actor seconds)
  (let ((name (and (sound-on actor) (sound-of actor))))
    (when name
      (let* ((from (state actor "time")) (to (+ from (* seconds (nth-value 1 (emitter-values actor))))) (score (and (eq :score (resource:kind (resource:named name))) (actor-target actor) name)))
        (setf (state actor "time") to)
        (when score
          (dolist (cue (score:passed score (if (zerop from) -1/1000000 from) to))
            (when (or (equal "" (property actor "cue")) (equal cue (property actor "cue"))) (signal-target actor))))
        (when (and (zerop (property actor "loop")) (>= to (sound-seconds name))) (setf (state actor "enabled") (property actor "on")))))))
(defun sound-toggle (actor) (setf (state actor "enabled") (- 1 (state actor "enabled")) (state actor "time") 0))

(register-kind "Sound" '(("sound" "" nil nil "sound") ("gain" 1 0 4) ("pitch" 1 .25 4) ("radius" 4 .1d0 200)
                         ("rolloff" 1 0 8) ("room" 0 0 1) ("drive" "" nil nil "text") ("gainBy" 0 -4 4) ("pitchBy" 0 -4 4)
                         ("on" 1 0 1 "integer") ("loop" 1 0 1 "integer") ("cue" "" nil nil "text"))
  :step 'sound-step :receive 'sound-toggle
  :documentation "Plays a sound or a score from where it stands. Events start and stop it, and a score's cues activate the chosen receiver."
  :field-units '(("radius" . "scene units") ("pitch" . "x"))
  :field-help '(("sound" . "The sound or score to play.") ("gain" . "How loud it is.") ("radius" . "How far away it is still at full volume.")
                ("pitch" . "Playback speed. A value of 2 is an octave higher. Cues follow the same clock.")
                ("room" . "Blend stereo reflections into this sound, from 0 to 1.") ("rolloff" . "How quickly it fades beyond its radius.")
                ("drive" . "A number from the parent, such as speed or a gate's amount.")
                ("gainBy" . "Gain added per unit of the parent value.") ("pitchBy" . "Playback speed added per unit of the parent value.")
                ("on" . "Set to 1 to start with the scene, or 0 to wait for an event.") ("loop" . "Set to 1 to play it again and again.")
                ("cue" . "Only this cue activates the receiver. Leave it empty for every cue.")))

(defun playing-sounds (world)
  "What WORLD sounds like now, as lists of an actor path, a resource, its position, gain, radius, rolloff, pitch and room."
  (loop for actor in (world-actors world)
        for name = (and (equal "Sound" (actor-kind actor)) (plusp (world-clock world)) (sound-on actor) (sound-of actor))
        when name collect (multiple-value-bind (x y z) (position-of actor)
                            (multiple-value-bind (gain pitch) (emitter-values actor)
                              (list (actor-path actor) name (list x y z) (* gain (muffled world actor)) (property actor "radius")
                                    (property actor "rolloff") pitch (property actor "room"))))))
