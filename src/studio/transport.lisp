(defpackage #:lisp-graphics/studio/transport
  (:use #:cl #:lisp-graphics/scene #:lisp-graphics/studio/model)
  (:local-nicknames (#:m #:lisp-graphics/studio/model) (#:s #:lisp-graphics/scene/display)
                    (#:doc #:lisp-graphics/scene/document) (#:rig #:lisp-graphics/scene/rig)
                    (#:app #:lisp-graphics/app) (#:ui #:lisp-graphics/ui) (#:a #:lisp-graphics/ui/runtime)
                    (#:draw #:lisp-graphics/render) (#:audio #:lisp-graphics/audio) (#:resource #:lisp-graphics/resource)
                    (#:r #:lisp-graphics/studio/replay) (#:c #:lisp-graphics/studio/core))
  (:documentation "Play a draft of a scene, record it and go back to any moment of it.")
  (:export #:transport #:make-transport #:play #:pause #:stop #:playing-p #:scrub #:advance-time #:step-time #:time-in #:convert-time #:loop-range #:set-range #:set-markers #:markers #:key-value #:application-log #:observe-application #:replay-application
           #:begin #:step-run #:go-to #:scene-adapter #:tune-property))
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

(defun apply-tuning (world edit)
  (let* ((path (field edit "path")) (actor (or (locate world path) (error "No actor at ~A" path)))
         (key (field edit "key")) (value (field edit "value")) (before (property actor key)))
    (unless (and (or (realp before) (stringp before)
                     (and (rig:rig-of actor) (member key '("keys" "performance") :test #'equal))) (equalp before (field edit "expected")))
      (error "~A on ~A changed since selection." key path))
    (doc::properties (actor-kind actor) (object "props" (object key value)))
    (setf (gethash key (actor-properties actor)) value)
    (lisp-graphics/scene/consumer:settle world)))

(defun tune-property (run path key value &key (expected (property (locate (r:state run) path) key)))
  "Record a property change at the current live tick. Seeking replays it without altering the draft."
  (unless (= (r:cursor run) (r:duration run)) (error "Return to Live before changing a recorded value."))
  (r:append-step run 0 (object "tune" (object "path" path "key" key "expected" expected "value" value))))

(defun scene-adapter (project scene)
  "Capture the draft and drive the same WORLD-SCENE as a standalone application.
The editor borrows its world while keeping selection and camera on the presenter."
  (let ((factory (project-factory project :scene scene)))
    (r:make-adapter scene (format nil "scene/2/~:[plain~;~:*~{~A~^+~}~]" (mapcar #'rig::rig-revision (rigs)))
      (lambda (seed) (declare (ignore seed)) (funcall factory))
      (lambda (root dt input)
        (let ((path (field input "trigger")) (tune (field input "tune")))
          (if tune (apply-tuning (s:live-world root) tune)
              (progn
                (setf (s:held-keys root) (coerce (field input "keys" #()) 'list))
                (lisp-graphics/run/trace:span ("Simulation")
                  (lisp-graphics/core:drive root
                    :events (when path (list (list :trigger (unless (equal path "") path))))
                    :seconds (when (plusp dt) dt)))))))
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


(defclass transport ()
  ((now :initform 0 :accessor current-time) (playing :initform nil :reader playing-p)
   (end :initarg :duration :reader end-time) (range :initform nil :reader loop-range) (markers :initform nil :reader markers)
   (to-seconds :reader to-seconds :initarg :to-seconds) (to-beats :reader to-beats :initarg :to-beats)
   (rates :reader rates :initarg :rates))
  (:documentation "A play position and a half-open loop in seconds, shared by editors."))
(defun make-transport (duration &key (sample-rate 48000) (tick-rate 60) (frame-rate 24) (to-seconds #'identity) (to-beats #'identity))
  "Use positive DURATION seconds. TO-SECONDS and TO-BEATS map musical time, including tempo changes."
  (unless (every #'plusp (list duration sample-rate tick-rate frame-rate)) (error "Use positive durations and rates."))
  (make-instance 'transport :duration duration :to-seconds to-seconds :to-beats to-beats
                            :rates (list :second 1 :sample sample-rate :tick tick-rate :frame frame-rate)))
(defun convert-time (transport value from to)
  "Convert between :BEAT, :SECOND, :SAMPLE, :TICK and :FRAME. Positions remain fractional until a caller rounds."
  (flet ((rate (unit) (or (getf (rates transport) unit) (error "Unknown time unit ~A" unit))))
    (let ((seconds (if (eq from :beat) (funcall (to-seconds transport) value) (/ value (rate from)))))
      (if (eq to :beat) (funcall (to-beats transport) seconds) (* seconds (rate to))))))
(defun time-in (transport &optional (unit :second))
  "The play position in UNIT."
  (convert-time transport (current-time transport) :second unit))
(defun scrub (transport value &optional (unit :second))
  "Seek without changing play state. A position outside the work stops at the nearest end."
  (setf (current-time transport) (max 0 (min (end-time transport) (convert-time transport value unit :second)))))
(defun set-range (transport from to &optional (unit :second))
  "Loop from FROM up to TO. NIL clears the loop."
  (let ((range (when from (list (convert-time transport from unit :second) (convert-time transport to unit :second)))))
    (when (and range (not (and (<= 0 (first range)) (< (first range) (second range)) (<= (second range) (end-time transport)))))
      (error "Select a nonempty loop inside the work."))
    (setf (slot-value transport 'range) range)))
(defun set-markers (transport markers &optional (unit :second))
  "Replace the named marks, (NAME POSITION) pairs. MARKERS returns them in seconds."
  (setf (slot-value transport 'markers)
        (sort (loop for (name at) in markers for time = (convert-time transport at unit :second)
                    do (unless (<= 0 time (end-time transport)) (error "The marker ~A is outside the work." name))
                    collect (list name time)) #'< :key #'second)))
(defun play (transport)
  "Resume play, restarting at the loop start if outside it."
  (destructuring-bind (from to) (or (loop-range transport) (list 0 (end-time transport)))
    (unless (and (<= from (current-time transport)) (< (current-time transport) to)) (scrub transport from)))
  (setf (slot-value transport 'playing) t))
(defun pause (transport)
  "Hold the current position."
  (setf (slot-value transport 'playing) nil))
(defun stop (transport)
  "Pause and return to the beginning of the work or the loop."
  (pause transport) (scrub transport (or (first (loop-range transport)) 0)))
(defun step-time (transport delta &optional (unit :frame))
  "Move by DELTA units in either direction and pause."
  (pause transport) (scrub transport (+ (time-in transport unit) delta) unit))
(defun advance-time (transport seconds)
  "Advance playback by SECONDS. Return the new time and the number of complete loop crossings."
  (check-type seconds (real 0))
  (let ((next (+ (current-time transport) seconds)) (range (loop-range transport)))
    (cond ((not (playing-p transport)) (values (current-time transport) 0))
          (range (destructuring-bind (from to) range
                   (multiple-value-bind (turns into) (floor (- next from) (- to from))
                     (values (scrub transport (+ from into)) turns))))
          (t (when (>= next (end-time transport)) (pause transport)) (values (scrub transport next) 0)))))
(defun key-value (keys time)
  "Sample a score or animation curve at TIME."
  (lisp-graphics/score:key-value keys time))
(setf (documentation 'playing-p 'function) "Whether this transport advances."
      (documentation 'loop-range 'function) "Loop endpoints in seconds, or NIL."
      (documentation 'markers 'function) "The transport's ordered (NAME SECOND) markers.")

(defun event-data (value)
  (typecase value
    (null #())
    (string (copy-seq value))
    (symbol (object "symbol" (symbol-name value) "package" (package-name (symbol-package value))))
    (integer value)
    (real (float value 1d0))
    (character (object "character" (char-code value)))
    ((or list vector) (map 'vector #'event-data value))
    (t (object "unavailable" (princ-to-string (type-of value))))))
(defun event-value (value)
  (typecase value
    (hash-table (cond ((field value "symbol")
                       (multiple-value-bind (symbol status) (find-symbol (field value "symbol") (field value "package"))
                         (unless status (error "Unknown recorded symbol.")) symbol))
                      ((field value "character") (code-char (field value "character")))
                      (t (error "The input contains an external object."))))
    (string value)
    (vector (map 'list #'event-value value))
    (t value)))
(defun application-log (name options &key (limit 1800))
  "Bounded capture for APP:RUN. Supply OBSERVE-APPLICATION as its observer, with the resulting run."
  (let ((launch (object "width" (getf options :width 1280) "height" (getf options :height 800)
                        "rate" (or (getf options :rate) 0) "viewports" (event-data (getf options :viewports))
                        "seeded" (if (getf options :seed) 1 0))))
    (r:start (r:make-adapter name "application/1" nil nil nil) c::*image-revision* :launch launch
             :seed (or (getf options :seed) 0) :limit limit)))
(defun observed-controls (host)
  (map 'vector (lambda (row)
                 (object "name" (princ-to-string (getf row :id)) "role" (string-downcase (getf row :role))
                         "title" (if (eq (getf row :role) :field) "" (getf row :title))
                         "bounds" (coerce (getf row :bounds) 'vector) "focused" (if (getf row :focused) 1 0)))
       (a:snapshot host)))
(defun observed-draws (host)
  (map 'vector
       (lambda (draw)
         (let ((data (draw:draw-data draw)))
           (object "name" (draw:draw-name draw) "mesh" (princ-to-string (draw:draw-mesh draw))
                   "instances" (or (draw:draw-instances draw) 1)
                   "buffer" (if data (lisp-graphics/studio/objects::digest data) ""))))
       (draw:draws host)))
(defun observed-cues (frame)
  (coerce (loop for (nil number cue) in (getf frame :events) when (typep cue 'audio:cue)
                collect (object "index" number "name" (princ-to-string (audio:cue-name cue)) "gain" (audio:cue-gain cue)
                                "viewer" (or (audio:cue-viewer-id cue) 0) "clip" (or (audio:cue-clip cue) 0)
                                "position" (event-data (audio:cue-position cue)))) 'vector))
(defun observe-application (run frame &key external channels)
  "Append one APP:RUN observer FRAME. EXTERNAL and CHANNELS are detached JSON data supplied by the caller."
  (let ((observation (or channels (object)))
        (inputs (object "events" (event-data (getf frame :input)) "viewers" (event-data (getf frame :input-viewers))
                        "lifecycle" (event-data (getf frame :input-lifecycle))
                        "advance" (if (getf frame :seconds) 1 0) "external" (or external #()))))
    (let ((host (app:observed-host)))
      (when host
        (setf (gethash "hostSize" inputs) (vector (app:width host) (app:height host)))
        (let ((root (app:root host)))
          (when (typep root 's:world-scene)
            (setf (gethash "simulation" observation) (observe-world (s:live-world root))))
          (unless (gethash "geometry" observation)
            (setf (gethash "geometry" observation)
                  (if (typep root 'ui:component) (observed-controls host) (observed-draws host))))
          (unless (gethash "sound" observation) (setf (gethash "sound" observation) (observed-cues frame))))))
    (setf (gethash "timing" observation) (object "tick" (getf frame :tick) "elapsed" (getf frame :elapsed)
                                                "dropped" (getf frame :dropped-time))
          (gethash "viewers" observation) (map 'vector (lambda (v) (vector (first v) (second v) (third v))) (getf frame :viewers))
          (gethash "resources" observation)
          (map 'vector (lambda (change)
                         (vector (first change) (princ-to-string (second change)) (princ-to-string (third change))
                                 (or (ignore-errors (resource:published-revision (third change))) "")))
               (getf frame :resources)))
    (multiple-value-bind (elapsed cpu allocated draw)
        (when (app:observed-host) (app:sample-cost (app:observed-host)))
      (r:append-capture run (or (getf frame :seconds) 0) inputs observation
                        :micros (or elapsed 0) :cpu (or cpu 0) :allocated (or allocated 0) :draw (or draw 0)
                        :owner (when (app:observed-host)
                                 (princ-to-string (class-name (class-of (app:root (app:observed-host))))))))))
(defun replay-input (host input)
  (let ((viewers (app:viewers host)))
    (loop for event across (field input "events") for id across (field input "viewers") for i from 0
          for change = (event-value (aref (field input "lifecycle") i))
          for current = (find id viewers :key #'app:viewer-id)
          collect
          (case (first change)
            (:join
             (let ((viewer (lisp-graphics/app/runtime:new-viewer host (second change) (third change))))
               (unless (= id (app:viewer-id viewer)) (error "Unexpected viewer ~D on replay." id))
               (push viewer viewers)
               (lisp-graphics/app/runtime:viewer-change viewer :join)))
            (:leave
             (unless current (error "Viewer ~D already left." id))
             (setf viewers (remove current viewers))
             (lisp-graphics/app/runtime:viewer-change current :leave))
            (t (unless current (error "Viewer ~D is missing." id))
               (lisp-graphics/app/runtime:from-viewer current (event-value event)))))))

(defun restore-host-size (host input)
  (let ((size (gethash "hostSize" input)))
    (when size
      (let ((w (aref size 0)) (h (aref size 1)))
        (check-type w (integer 1 *))
        (check-type h (integer 1 *))
        (unless (and (= w (app:width host)) (= h (app:height host)))
          (when (typep host 'a:application)
            (setf (a:app-width host) w (a:app-height host) h))
          (lisp-graphics/app/runtime:resize host w h))))))
(defun replay-application (source factory &key supply inspect)
  "Drive a trusted FACTORY with a capture's ordered viewer inputs and durations. SUPPLY injects recorded external data.
INSPECT maps each frame to new JSON observation channels. Return the independent run and comparison."
  (let* ((info (r:describe-run source)) (launch (field info "launch"))
         (options (list :width (field launch "width") :height (field launch "height")
                        :viewports (event-value (field launch "viewports"))
                        :rate (when (plusp (field launch "rate")) (field launch "rate"))
                        :seed (when (plusp (field launch "seeded")) (field info "seed"))))
         (next (application-log (field info "scenario") options :limit (max 1 (r:duration source)))) (external nil))
    (unless (and (equal "application/1" (field info "build")) (zerop (field info "discarded")))
      (error "Missing launch frames. Only the retained observations can be inspected."))
    (let ((host (apply #'lisp-graphics/app:run factory
                       :observe (lambda (frame)
                                  (observe-application next frame :external external :channels (when inspect (funcall inspect frame)))) options)))
      (unwind-protect
           (loop for i from 2 to (r:duration source) for row = (r:sample source i) for input = (field row "input")
                 do (restore-host-size host input)
                    (setf external (field input "external"))
                    (unless (equalp external #())
                      (unless supply (error "No external input provider for sample ~D." i)) (funcall supply host external))
                    (lisp-graphics/app:drive host :seconds (when (plusp (field input "advance")) (field row "seconds"))
                      :events (replay-input host input)))
        (lisp-graphics/app:stop host)))
    (values next (r:compare-runs source next))))
