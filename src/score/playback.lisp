(in-package #:lisp-graphics/score)

(defclass player ()
  ((score :initarg :score :reader player-score)
   (parts :initarg :parts :accessor player-parts)
   (audio :initarg :audio :accessor player-audio)
   (cursor :initform 0 :accessor player-frame)
   (playing :initarg :playing :accessor playing-p)
   (pending :initform nil :accessor pending-change))
  (:documentation "A score playing against the sample clock. Pending changes replace the audio at a beat boundary."))
(setf (documentation 'player-parts 'function) "The currently audible parts of this player."
      (documentation 'playing-p 'function) "Whether this player is advancing.")
(defun make-player (score &key (playing t))
  "Create a sample-clock player from a score or resource name. Give the result to CANVAS:MUSIC in native windows."
  (let* ((score (if (typep score 'score) score (resource:value score)))
         (parts (or (remove-if-not #'part-solo (score-parts score)) (remove-if #'part-mute (score-parts score)))))
    (make-instance 'player :score score :playing playing :parts parts :audio (render score :parts parts))))
(defun player-beat (player)
  "The beat of the next sample, accounting for tempo sections."
  (beat-at (player-score player) (/ (player-frame player) +rate+)))
(defun time-frame (score beat) (round (* +rate+ (seconds score beat))))
(defun change-music (player &key section part (enabled t) (playing t play-p))
  "Queue a SECTION jump, PART mute or unmute, and/or PLAYING state. Changes on the same upcoming beat combine.
Use part names or item IDs. A stopped player accepts changes at its current position."
  (let* ((score (player-score player)) (here (player-frame player)) (old (pending-change player))
         (at (if (playing-p player)
                 (min (floor (length (player-audio player)) 2) (time-frame score (1+ (floor (player-beat player))))) here))
         (parts (if old (getf old :parts) (player-parts player)))
         (target (getf old :target))
         (audio (getf old :audio (player-audio player))))
    (when part
      (let* ((all (score-parts score)) (one (or (find part all :test #'equal :key #'resource:item-id)
                                                (find part all :test #'string-equal :key #'part-name)
                                                (error "No part called ~A." part))))
        (setf parts (loop for entry in all when (if (eq entry one) enabled (member entry parts)) collect entry)
              audio (render score :parts parts))))
    (when section
      (let ((entry (or (find section (score-sections score) :test #'string-equal :key #'second)
                       (and (string-equal section "Start") (list 0)) (error "No section called ~A." section))))
        (setf target (time-frame score (first entry)))))
    (setf (pending-change player)
          (list :frame at :parts parts :audio audio :target target
                :playing (if play-p playing (getf old :playing (playing-p player)))))
    (when (<= at here) (apply-change player))
    player))
(defun apply-change (player)
  (let ((change (shiftf (pending-change player) nil)))
    (setf (player-audio player) (getf change :audio) (player-parts player) (getf change :parts)
          (player-frame player) (or (getf change :target) (player-frame player))
          (playing-p player) (getf change :playing))))
(defun music-frames (player frames)
  "Return FRAMES of stereo samples, splitting a block at scheduled transitions and loop boundaries."
  (check-type frames (integer 0 *))
  (let ((out (silence frames)) (offset 0))
    (loop
      (let* ((at (player-frame player)) (audio (player-audio player))
             (end (floor (length audio) 2)) (next (getf (pending-change player) :frame)))
        (cond ((and next (>= at next)) (apply-change player))
              ((not (playing-p player)) (return))
              ((>= at end) (setf (player-frame player) 0)
               (unless (score-loop (player-score player)) (setf (playing-p player) nil)))
              ((>= offset frames) (return))
              (t (let ((count (min (- frames offset) (- (or next end) at))))
                   (replace out audio :start1 (* 2 offset) :start2 (* 2 at) :end2 (* 2 (+ at count)))
                   (incf (player-frame player) count) (incf offset count))))))
    out))

(defun transcode (source target from to)
  (let ((codec (ecase to (:wav "pcm_s16le") (:flac "flac") (:ogg "libvorbis"))))
    (multiple-value-bind (output error status)
        (uiop:run-program (list "ffmpeg" "-nostdin" "-y" "-loglevel" "error" "-protocol_whitelist" "file"
                                "-f" (string-downcase from) "-i" (namestring source) "-map" "0:a:0"
                                "-ar" "48000" "-ac" "2" "-c:a" codec "-f" (string-downcase to) (namestring target))
                          :output :string :error-output :string :ignore-error-status t)
      (declare (ignore output))
      (unless (zerop status) (error "Could not convert ~A to ~A. ~A" from to error))
      target)))
(defun audio-bytes (samples format)
  "Encode stereo samples in :WAV, :FLAC or :OGG format. The latter two use FFmpeg."
  (if (eq format :wav) (wav-bytes samples)
      (uiop:with-temporary-file (:pathname source :type "wav")
        (uiop:with-temporary-file (:pathname target :type "audio")
          (file-bytes (transcode (write-wav samples source) target :wav format))))))
(defun read-compressed (file format)
  (uiop:with-temporary-file (:pathname target :type "wav")
    (read-wav (transcode file target format :wav))))

(setf (documentation 'clip-take 'function) "ID of the microphone take used in this clip, when present."
      (documentation 'score-freezes 'function) "Library exports and the source revisions used to make them.")
(defun add-recording (part sound start seconds)
  "Keep SOUND as a microphone pass of PART starting at a beat and lasting SECONDS."
  (let* ((takes (part-takes part))
         (take (list :name (format nil "Mic ~D" (1+ (length takes))) :sound sound :id (resource:new-id)
                     :start start :seconds seconds)))
    (setf (part-takes part) (checked-takes (append takes (list take))))
    take))
(defun recording-clip (score take from to)
  "The portion of a microphone recording between beats FROM and TO."
  (let* ((beat (getf take :start)) (start (max beat from))
         (offset (- (seconds score start) (seconds score beat)))
         (duration (min (- (getf take :seconds) offset) (- (seconds score to) (seconds score start)))))
    (unless (and (< from to) (plusp duration)) (error "This recording does not overlap the range."))
    (make-instance 'clip :take (getf take :id) :start start :length duration :from offset :sound (getf take :sound))))
(defun use-recording (score part take from to)
  "Splice the selected microphone range into PART, preserving both sides of earlier passes and unrelated clips."
  (unless (member take (part-takes part)) (error "Choose a take of this part."))
  (let* ((new (recording-clip score take from to))
         (at (seconds score (clip-start new))) (end (+ at (clip-length new))))
    (setf (part-clips part)
          (append
           (loop for clip in (part-clips part)
                 for a = (seconds score (clip-start clip)) for b = (+ a (or (clip-length clip) 0))
                 if (or (null (clip-take clip)) (>= a end) (<= b at)) collect clip
                 else append (remove nil
                                    (list (when (< a at) (remade clip 'length (- at a) 'resource::id (resource:item-id clip)))
                                          (when (> b end) (remade clip 'start (beat-at score end) 'length (- b end)
                                                                 'from (+ (clip-from clip) (- end a)))))))
           (list new)))
    new))
