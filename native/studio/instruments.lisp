(in-package #:lisp-graphics/studio/native)

(defparameter *space-fields*
  '((:height "Height" -20 20 0 "m") (:radius "Radius" 1/10 200 4 "m")
    (:rolloff "Rolloff" 0 8 1) (:room "Room" 0 1 0)))

(defun space-controls (editor)
  (let ((here (editor-place editor)) (options (space-settings editor)))
    (append
     (list (db-row (studio-text "Emitter preview" "body strong")
                   (ui:button "Reset" :id "place-reset" :on-activate :place :width 68 :disabled (null here)))
           (ui:surface
            (lambda ()
              (canvas:box 0 0 20 12 (ui:ink :base))
              (loop for n from 2 below 20 by 2 do (canvas:line n 0 n 12 (ui:ink :edge) 130 .04))
              (loop for n from 2 below 12 by 2 do (canvas:line 0 n 20 n (ui:ink :edge) 130 .04))
              (canvas:box 9 5.8 2 .4 (ui:ink :subtle))
              (canvas:box 9.8 5 .4 1 (ui:ink :subtle))
              (when here (p:circle p:*surface* (+ 10 (first here)) (+ 6 (second here)) .48 (ui:ink :accent))))
            :id "place" :columns 20 :rows 12 :height 152 :on-pointer :place :accessible-name "Drag to position the emitter around the listener")
           (studio-copy (if here (title "X ~,1F m   Z ~,1F m   /   ~,1F m away" (first here) (second here)
                                      (sqrt (loop for x in (cons (getf options :height 0) here) sum (* x x))))
                            "Drag to hear the sound around you.")))
     (loop for (key label low high default unit) in *space-fields*
           collect (db-row (studio-text label "body" 80)
                           (ui:number-field (getf options key default) :id (title "space-~(~A~)" key)
                                            :subject key :on-change :set-space :default default
                                            :low low :high high :unit unit :step (if (eq key :room) .05 .1))))
     (list (studio-copy "Use these radius, rolloff and room values on a Sound in your scene. The source stays dry.")))))

(defun refresh-placement (editor)
  (let ((new (getf (placed-gains editor) :placement)) (old (mixer-placement *mixer*)))
    (when (and new old (placement-room old) (placement-room new))
      (setf (placement-room new) (placement-room old)))
    (when (and (typep editor 'score-editor) (editor-playing editor) (eq :collider *synth*)
               (not (mixer-transport *mixer*)))
      (change-on *synth* editor))
    (setf (mixer-placement *mixer*) new)))

(defmethod ui:handle-action ((editor spatial-preview) (verb (eql :place)) event)
  (if (null (ui:event-value event))
      (setf (editor-place editor) nil (space-settings editor) nil (moving-source editor) nil)
      (destructuring-bind (kind x z &rest more) (ui:event-value event)
        (declare (ignore more))
        (when (eq :down kind) (setf (moving-source editor) t))
        (unless (moving-source editor) (return-from ui:handle-action nil))
        (setf (editor-place editor) (list (max -10 (min 10 (- x 10))) (max -6 (min 6 (- z 6)))))
        (when (eq kind :up) (setf (moving-source editor) nil))))
  (refresh-placement editor))

(defmethod ui:handle-action ((editor spatial-preview) (verb (eql :set-space)) event)
  (let ((key (ui:event-subject event)) (n (studio-number (ui:event-value event))))
    (destructuring-bind (key label low high &rest more) (assoc key *space-fields*)
      (declare (ignore label more))
      (unless (<= low n high) (error "Use a value from ~A to ~A" low high))
      (setf (getf (space-settings editor) key) n))
    (unless (editor-place editor) (setf (editor-place editor) '(0 0)))
    (refresh-placement editor)))

(defun kit-zone (part pitch)
  (find-if (lambda (zone) (and (= (getf zone :low 0) pitch (getf zone :high 127) (getf zone :root 60))
                               (= (getf zone :min 0) 0) (= (getf zone :max 4) 4)))
           (score:part-zones part)))

(defun kit-view (editor sources)
  (let ((part (score-part editor)) (selected (drum-selected editor)))
    (studio-scroll
     "kit-editor"
     (append
      (list (db-row (studio-text "Drum kit" "body strong")
                    (ui:button "Keyboard" :id "close-kit" :on-activate :show-kit :width 106))
            (keyboard-controls editor)
            (studio-copy "Drag a voice or WAV onto a pad, or select a sound and press a pad. Tap assigned pads to play."))
      (when sources
        (list (rows "kit-sources"
                    (loop for (name label) in sources
                          collect (ui:button label :id (title "drum/~(~A~)" name) :on-activate :drum-source
                                             :value name :height 30 :width :grow :style (if (eq selected name) :selected :item)))
                    32 :height (min 96 (* 32 (length sources))))))
      (unless sources (list (studio-copy "Make a voice or import a WAV first.")))
      (loop for row from 0 below 3 collect
        (ui:row
         (loop for pitch from (+ 60 (* row 4)) repeat 4 for zone = (kit-zone part pitch)
               collect (ui:column
                        (list (ui:button (if zone (string-downcase (getf zone :sound)) "Assign")
                                         :id (title "drum-pad-~D" pitch) :on-activate :drum-hit :subject pitch
                                         :on-drop :drum-drop :width :grow :height 48 :style (if zone :selected :button))
                              (ui:row (list (studio-text (title "~A" (note-name pitch)) "body subtle")
                                            (when zone (ui:button "Clear" :id (title "drum-clear-~D" pitch)
                                                                  :on-activate :drum-clear :value pitch :style :quiet :width 56)))
                                      :height 24))
                        :gap 2 :width :grow :height 74 :class "panel"))
         :height 74 :gap 8))
      (key-takes editor)))))

(defmethod ui:handle-action ((editor score-editor) (verb (eql :show-kit)) event)
  (setf (kit-open editor) (ui:event-value event) (drum-selected editor) nil))

(defmethod ui:handle-action ((editor score-editor) (verb (eql :drum-source)) event)
  (let ((source (ui:event-value event)))
    (setf (drum-selected editor) (unless (eq source (drum-selected editor)) source))))

(defun set-pad (editor pitch source)
  (check-type pitch (integer 60 71))
  (let* ((part (score-part editor)) (old (kit-zone part pitch)))
    (when old (setf (score:part-zones part) (remove old (score:part-zones part))))
    (when source
      (push (list :id (or (getf old :id) (resource:new-id)) :sound source :low pitch :high pitch :root pitch :min 0 :max 4)
            (score:part-zones part)))
    (setf (drum-selected editor) nil)
    (keep-contents editor)
    (when source (hear-note editor pitch))))

(defmethod ui:handle-action ((editor score-editor) (verb (eql :drum-drop)) event)
  (let ((from (ui:event-value event)))
    (when (uiop:string-prefix-p "drum/" from)
      (let ((name (subseq from 5)))
        (set-pad editor (ui:event-subject event)
                 (or (first (assoc name (voice-recordings editor) :test #'string-equal))
                     (and (project-voice-p name) (resource:name (resource:named name)))
                     (error "Use a voice or WAV from this project.")))))))

(defmethod ui:handle-action ((editor score-editor) (verb (eql :drum-hit)) event)
  (let ((pitch (ui:event-subject event)))
    (cond ((drum-selected editor) (set-pad editor pitch (drum-selected editor)))
          ((kit-zone (score-part editor) pitch) (enter-key editor pitch) (release-key editor pitch))
          (t (note "Select a sound first or drag it here")))))
(defmethod ui:handle-action ((editor score-editor) (verb (eql :drum-clear)) event)
  (set-pad editor (ui:event-value event) nil))

(defun patch-file (editor)
  (make-pathname :type "synth" :defaults (pathname (editor-path editor))))

(defun patch-text (editor)
  (or (studio:current-text (panel-project editor) (patch-file editor)) "(sin-osc.ar hz)"))

(defun collider-installed-p ()
  "True where cl-collider can load. On macOS it needs the SuperCollider application."
  #-darwin t
  #+darwin (some #'uiop:directory-exists-p '("/Applications/SuperCollider.app/" "/Applications/SuperCollider/SuperCollider.app/")))
(defun load-collider ()
  "Load the part of Studio that plays scores with SuperCollider."
  (unless (find-package :lisp-graphics/studio/collider)
    (unless (collider-installed-p) (error "Install SuperCollider in Applications to use it here."))
    (asdf:load-system :lisp-graphics/collider)))

(defun patch-samples (editor voice &optional (text (patch-text editor)))
  (let ((stamp (list text (copy-tree (score:voice-form voice)))))
    (unless (equal (first (pending-patch editor)) stamp)
      (unless (trusted-p (panel-project editor)) (error "Trust this project before loading SuperCollider."))
      (load-collider)
      (let ((samples (uiop:symbol-call :lisp-graphics/studio/collider :render-instrument text voice)))
        (setf (pending-patch editor) (list stamp samples))))
    (second (pending-patch editor))))

(defun preview-voice (editor voice)
  (if (eq (sound-inspector editor) :lisp) (patch-samples editor voice)
      (voice-on *synth* voice)))

(defun patch-controls (editor)
  (let ((voice (current-voice editor)))
    (list (studio-section "SuperCollider")
          (studio-copy "Use hz for pitch and cutoff for the filter. Level and the envelope shape the output.")
          (settings-group voice :sound) (settings-group voice :volume)
          (setting-row voice :low-pass "Cutoff" 40 20000 "Hz")
          (studio-copy "Freeze makes a WAV for your project. The program plays it without SuperCollider."))))

(defmethod ui:handle-action ((editor voice-editor) (verb (eql :instrument-text)) event)
  (let* ((text (ui:event-value event)) (voice (current-voice editor)) (path (patch-file editor))
         (previous (studio:current-text (panel-project editor) path)) (samples (patch-samples editor voice text)))
    (unless (equal previous text)
      (apply-edit (panel-designer editor)
                  (make-instance 'studio:save-file :project (panel-project editor) :path path :before previous :text text)))
    (audition-wave editor voice :samples samples)
    (note (title "Saved ~A" (file-namestring path)))))

(defmethod page-view :around ((editor voice-editor))
  (unless (eq (sound-inspector editor) :lisp) (return-from page-view (call-next-method)))
  (let* ((voice (current-voice editor)) (text (patch-text editor))
         (samples (when (equal (list text (score:voice-form voice)) (first (pending-patch editor)))
                    (second (pending-patch editor)))))
    (ui:column
     (list (studio-section "Instrument signal" (file-namestring (patch-file editor)))
           (studio-copy "Enter a Lisp signal and press Enter to render, save and listen.")
           (ui:text-field text :id "instrument-text" :on-commit :instrument-text :class "code" :height 46 :width :grow)
           (studio-copy "Signals   sin-osc.ar   saw.ar   pulse.ar   lf-tri.ar   white-noise.ar   rlpf.ar   hpf.ar")
           (studio-copy "Combine two signals with +, - or *. Try (+ (sin-osc.ar hz) (* 0.2 (saw.ar (* 2 hz))))")
           (if samples (wave-view editor (score:peaks samples 480) (/ (length samples) 2 score:+rate+))
               (studio-copy "Press Play to render the signal with these settings."))
           (studio-section "Keyboard" "C2 to B4")
           (ui:surface (lambda () (paint-keys (sounding-key editor))) :id "keys" :fit :fill :columns 21 :rows 6
                       :height 92 :width :grow :on-pointer :key :accessible-name "Play SuperCollider instrument"))
     :width :grow :height :grow :gap 8)))

(defun play-patch-key (editor event)
  (destructuring-bind (kind x y &rest more) (ui:event-value event)
    (declare (ignore more))
    (case kind
      (:up (setf (sounding-key editor) nil))
      (:down
       (let ((voice (from-text editor (editor-text editor))) (pitch (voice-key x y)))
         (setf (score:setting voice :hz) (round (* 440 (expt 2 (/ (- pitch 69) 12)))) (sounding-key editor) pitch)
         (let ((previous (pending-patch editor)))
           (unwind-protect (apply #'play-samples (patch-samples editor voice) (placed-gains editor))
             (setf (pending-patch editor) previous))))))))

(defun audition-wave (editor voice &key start (samples (preview-voice editor voice)))
  (let* ((frames (floor (length samples) 2))
         (clock (tr:make-transport (/ frames score:+rate+)))
         (region (sound-region editor)) (points (when region (sort (loop for p in region collect (round (* p frames))) #'<)))
         (from (or (first points) 0)) (to (or (second points) frames))
         (again (looping-voice-p voice)))
    (tr:set-markers clock (list (list "In" from) (list "Out" to)) :sample)
    (when (and (< from to) (or region again)) (tr:set-range clock from to :sample))
    (if (and (null start) (eq editor (mixer-owner *mixer*)) (mixer-pcm *mixer*) (mixer-transport *mixer*))
        (replace-audition samples clock again)
        (apply #'play-samples samples :owner editor :transport clock
               :at (min (1- frames) (round (* (or start 0) frames)))
               :again again (placed-gains editor)))
    clock))

(defun load-wave (editor &optional (start 0))
  (audition-wave editor (current-voice editor) :start start))

(defun wave-position ()
  (let ((clock (mixer-transport *mixer*)))
    (if clock (round (tr:time-in clock :sample)) 0)))

(defun wave-navigation (duration)
  (db-row (studio-text (title "Waveform   ~,3F s   /   48 kHz   /   Stereo" duration) "body strong")
          (ui:button "In" :id "wave-in" :on-activate :seek-sound :subject :in :width 42)
          (ui:button "<" :id "wave-prev" :on-activate :seek-sound :subject :step :value -1 :width 32 :accessible-name "Back one sample")
          (ui:number-field (wave-position) :unit "sample" :id "wave-position" :on-change :seek-sound
                           :low 0 :high (round (* duration score:+rate+)) :step 1 :width 156)
          (ui:button ">" :id "wave-next" :on-activate :seek-sound :subject :step :value 1 :width 32 :accessible-name "Forward one sample")
          (ui:button "Out" :id "wave-out" :on-activate :seek-sound :subject :out :width 46)))

(defmethod ui:handle-action ((editor voice-editor) (verb (eql :seek-sound)) event)
  (let ((clock (or (and (mixer-pcm *mixer*) (mixer-transport *mixer*)) (load-wave editor))))
    (tr:pause clock)
    (case (ui:event-subject event)
      (:step (tr:step-time clock (ui:event-value event) :sample))
      (:in (tr:scrub clock (second (first (tr:markers clock)))))
      (:out (tr:scrub clock (second (second (tr:markers clock)))))
      (t (tr:scrub clock (round (studio-number (ui:event-value event))) :sample)))
    (setf (mixer-offset *mixer*) (wave-position))
    (core:invalidate editor)))

(defmethod core:advance ((editor voice-editor) dt)
  (declare (ignore dt))
  (when (and (mixer-transport *mixer*) (tr:playing-p (mixer-transport *mixer*))) (core:invalidate editor)))
