(defpackage #:lisp-graphics/audio
  (:use #:cl)
  (:local-nicknames (#:app #:lisp-graphics/app) (#:rt #:lisp-graphics/app/runtime) (#:sound #:lisp-graphics/audio/sound))
  (:import-from #:lisp-graphics/audio/sound #:sound #:file-octets)
  (:export #:sound #:file-octets #:play #:cue #:cue-name #:cue-viewer-id #:cue-clip #:emit #:level #:cue-gain #:cue-source #:cue-position))
(in-package #:lisp-graphics/audio)

(dolist (table '(sound::*sounds* lisp-graphics/audio/space::*spaces*
                 lisp-graphics/audio/emitter::*emitters* lisp-graphics/audio/mix::*levels*))
  (lisp-graphics/gl/bulk:local-table table))

(lisp-graphics/app/runtime:register-local
 'lisp-graphics/audio/mix::*master* (lambda (backend symbol) (declare (ignore backend)) (symbol-value symbol)))
(lisp-graphics/app/runtime:register-local
 'lisp-graphics/audio/throttle::*plays* (constantly nil))

(defstruct cue name source gain position viewer-id clip)
(defstruct (emitter (:include cue)) id ref rolloff offset (pitch 1) (room 0))
(setf (documentation 'cue-clip 'function) "Index of the clip selected by the simulation, starting at zero.")
(defmethod rt:audience ((event cue)) (cue-viewer-id event))
(setf (documentation 'cue-viewer-id 'function) "Return the recipient's session-local ID, or NIL for shared audio.")
(setf (documentation 'cue-name 'function) "Name of the registered sound to play once."
      (documentation 'cue-source 'function) "Optional source identifier used for per-emitter throttling."
      (documentation 'cue-gain 'function) "Linear gain requested for this playback."
      (documentation 'cue-position 'function) "Optional position in world coordinates, ordered X, Y, Z.")
(defun level (bus)
  "Read a bus's linear gain. Use SETF to change it and :MASTER to control the entire mix."
  (if (eq bus :master) (lisp-graphics/audio/mix:master) (lisp-graphics/audio/mix:level bus)))
(defun (setf level) (value bus)
  (if (eq bus :master) (setf (lisp-graphics/audio/mix:master) value)
      (setf (lisp-graphics/audio/mix:level bus) value)))

(defun check-source (name position gain clip)
  (unless (sound:named name) (error "No sound named ~S" name))
  (check-type gain (real 0 *))
  (when position
    (unless (and (= 3 (length position)) (every #'realp position))
      (error "Expected three coordinates for ~A" name)))
  (let ((count (length (sound:clips (sound:named name)))))
    (when (and clip (not (and (integerp clip) (<= 0 clip) (< clip count))))
      (error "No clip ~S in ~S (~D clips)" clip name count))
    count))

(defun emit (host id name &key position (gain 1.0) (ref 1.0) (rolloff 1.0) (offset 0) (clip 0) (pitch 1) (room 0))
  "Keep a looping emitter while its node draws it. ID is a string local to the node.
Call in CORE:RENDER or APP:RENDER-VIEW. Omit it on the next render to stop it.
POSITION is XYZ or NIL for stereo playback. REF is the full-volume radius.
PITCH is playback speed, from 1/4 to 4. ROOM blends native stereo reflections from 0 to 1.
Changing OFFSET seeks to that many seconds into CLIP, wrapping at the end."
  (check-type id string)
  (check-type ref (real (0) *))
  (check-type rolloff (real 0 *))
  (check-type pitch (real 1/4 4))
  (check-type room (real 0 1))
  (check-type offset (real 0 *))
  (check-type clip (integer 0 *))
  (check-source name position gain clip)
  (rt:submit host (list :emitter id)
             (make-emitter :name name :clip clip :position (copy-seq position) :gain gain
                           :id (format nil "node/~D/~A" (rt:node-key host) id)
                           :ref ref :rolloff rolloff :offset offset :pitch pitch :room room)))

(defun available-p (cue)
  "A live edit may remove a sound or variant between submission and presentation."
  (let ((sound (sound:named (cue-name cue))))
    (and sound (< (cue-clip cue) (length (sound:clips sound))))))

(defun play (host name &key source (gain 1.0) position (viewer nil private-p) clip)
  "Cue a declared sound once during this turn. POSITION is an optional XYZ sequence.
Supply :VIEWER to deliver it only to that viewer and throttle it independently.
CLIP selects a zero-based variant. Otherwise the simulation chooses once for all hosts."
  (when private-p (rt:require-viewer host viewer))
  (when source (check-type source string))
  (let ((id (and viewer (app:viewer-id viewer))) (count (check-source name position gain clip)))
    (when (lisp-graphics/audio/throttle:allow-play
           (format nil "~D:~A" (or id 0) name) source (* 1000 (app:elapsed host))
           (sound:interval (sound:named name)))
      (rt:emit host (make-cue :name name :gain gain :source source :viewer-id id
                              :clip (or clip (if (= count 1) 0 (random count)))
                              :position (copy-seq position))))))
