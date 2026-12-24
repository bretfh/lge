(defpackage #:lisp-graphics/audio
  (:use #:cl)
  (:local-nicknames (#:sound #:lisp-graphics/audio/sound))
  (:import-from #:lisp-graphics/audio/sound #:sound #:file-octets)
  (:export #:sound #:file-octets #:play #:cue #:cue-name #:cue-gain #:cue-source #:cue-position))
(in-package #:lisp-graphics/audio)

(dolist (table '(sound::*sounds* lisp-graphics/audio/space::*spaces*
                 lisp-graphics/audio/emitter::*emitters* lisp-graphics/audio/mix::*levels*))
  (lisp-graphics/gl/bulk:local-table table))

(lisp-graphics/app/runtime:register-local
 'lisp-graphics/audio/mix::*master* (lambda (backend symbol) (declare (ignore backend)) (symbol-value symbol)))
(lisp-graphics/app/runtime:register-local
 'lisp-graphics/audio/throttle::*plays* (constantly nil))

(defstruct cue name source gain position)
(setf (documentation 'cue-name 'function) "Name of the registered sound to play once."
      (documentation 'cue-source 'function) "Optional source identifier used for per-emitter throttling."
      (documentation 'cue-gain 'function) "Linear gain requested for this playback."
      (documentation 'cue-position 'function) "Optional position in world coordinates, ordered X, Y, Z.")
(defun play (host name &key source (gain 1.0) position)
  "Cue a declared sound once during this turn. POSITION is an optional XYZ sequence."
  (unless (sound:named name) (error "No sound named ~S" name))
  (check-type gain (real 0 *))
  (when position
    (unless (and (= 3 (length position)) (every #'realp position))
      (error "Expected three coordinates for ~A" name)))
  (when source (check-type source string))
  (when (lisp-graphics/audio/throttle:allow-play
         name source (* 1000 (lisp-graphics/app:elapsed host)) (sound:interval (sound:named name)))
    (lisp-graphics/app/runtime:emit
     host (make-cue :name name :gain gain :source source :position (copy-seq position)))))
