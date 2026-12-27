(in-package #:lisp-graphics/studio/native)

(defun footage-p (clip)
  (let ((name (and clip (score:clip-sound clip))))
    (and name (eq :video (ignore-errors (resource:kind (resource:named name)))))))

(defun footage-directory (revision)
  (uiop:ensure-directory-pathname (resource:cache "footage" revision)))

(defun footage-frame (name at)
  (let ((rev (resource:revision name)))
    (and rev (merge-pathnames (title "frame-~6,'0D.png" (floor (* 24 at))) (footage-directory rev)))))

(defun footage-count (name)
  (let ((rev (resource:revision name)))
    (when rev
      (let ((file (merge-pathnames "count" (footage-directory rev))))
        (and (probe-file file) (parse-integer (uiop:read-file-string file)))))))

(defun footage-format (path)
  (let ((type (pathname-type path)))
    (cond ((member type '("mov" "mp4") :test #'string-equal) "mov")
          ((member type '("mkv" "webm") :test #'string-equal) "matroska")
          (t (error "Choose a local MP4, WebM, MOV or MKV file.")))))

(defun decode-command (folder arguments)
  (multiple-value-bind (output message status)
      (uiop:run-program arguments :directory folder :output :string :error-output :string :ignore-error-status t)
    (unless (zerop status) (error "Cannot decode the video. ~A" message))
    output))

(defun decode-footage (name job)
  (let ((count (footage-count name)))
    (when count (return-from decode-footage count)))
  (let* ((path (resource:file name)) (revision (resource:revision name))
         (input (list "-v" "error" "-protocol_whitelist" "file" "-f" (footage-format path) "-i" (uiop:native-namestring path)))
         (target (footage-directory revision))
         (parent (uiop:pathname-parent-directory-pathname target))
         (folder (merge-pathnames (title "decode-~A/" (resource:new-id)) parent))
         (probe (append '("ffprobe" "-select_streams" "a:0" "-show_entries" "stream=index" "-of" "csv=p=0") input))
         (read (append '("ffmpeg" "-nostdin" "-n" "-xerror" "-threads" "2") input)))
    (when (probe-file folder) (error "Video cache is busy."))
    (ensure-directories-exist folder)
    (provider:progress job 1/10 "Reading video")
    (let ((audio (plusp (length (decode-command folder probe)))))
      (decode-command folder
        (append read '("-map" "0:v:0" "-vf" "fps=24:start_time=0,scale=w='min(1280,iw)':h='min(720,ih)':force_original_aspect_ratio=decrease"
                       "-threads" "2" "-frames:v" "2881" "-start_number" "0" "frame-%06d.png")))
      (let* ((count (length (directory (merge-pathnames "frame-*.png" folder))))
             (mix (merge-pathnames "mix.wav" folder)))
        (unless (<= 1 count 2880) (error "Choose a video with a picture, up to two minutes long."))
        (provider:progress job 4/5 "Reading audio")
        (if audio
            (decode-command folder
              (append read (list "-map" "0:a:0" "-af" "aresample=48000:async=1:first_pts=0" "-ar" "48000"
                                 "-ac" "2" "-t" (title "~,6F" (/ count 24)) "-c:a" "pcm_s16le" "mix.wav")))
            (score:write-wav (make-array (* count 4000) :element-type 'single-float :initial-element 0f0) mix))
        (unless (equal revision (resource:revision name)) (error "The video changed during import."))
        (provider:progress job 99/100)
        (with-open-file (out (merge-pathnames "count" folder) :direction :output) (princ count out))
        (unless (probe-file target) (rename-file folder target))
        count))))

(defmethod film:draw-picture ((kind (eql :video)) name seconds width height alpha)
  (let ((count (or (footage-count name) (error "Select ~A and decode the video in Films." name))))
    (when (< seconds (/ count 24))
      (let* ((file (footage-frame name seconds)) (image (p:make width height)))
        (unwind-protect
             (progn
               (p:clear image)
               (let ((p:*surface* image)) (film:draw-picture :image file seconds width height alpha))
               (p:image p:*surface* (p:pixels image) 0 0 width height 1))
          (p:dispose image))))))

(defun import-film-source (editor value)
  (let* ((path (or (uiop:file-exists-p (uiop:parse-native-namestring value)) (error "No file at ~A." value)))
         (panel (editor-panel editor)) (name (file-name (pathname-name path))))
    (footage-format path)
    (when (equal name "") (setf name "footage"))
    (let ((key (intern (string-upcase (free-name panel name)) :keyword)))
      (apply-edit (panel-designer editor) (studio:import-resource (panel-project editor) path :name (string-downcase key)))
      (refresh-resources panel)
      (unless (eq :video (resource:kind (resource:named key))) (error "Review the video registration in Assets."))
      (add-clip editor :sound key)
      (selected-clip editor))))

(defun begin-decode (editor clip)
  (when (film-job editor) (error "Wait for the current render to finish."))
  (let ((id (resource:item-id clip)) (name (score:clip-sound clip)))
    (setf (film-job editor)
          (provider:start-job (make-instance 'provider:job :operation "Decode video")
            (lambda (job) (list :footage id name (decode-footage name job)))))))

(defun finish-film-job (editor result)
  (if (and (consp result) (eq :footage (first result)))
      (destructuring-bind (tag id name count) result
        (declare (ignore tag))
        (let ((clip (and (part-with editor #'score:part-clips id) (clip-named editor id))))
          (when (and clip (eq (score:clip-sound clip) name) (null (score:clip-length clip)))
            (setf (score:clip-length clip) (/ count 24))
            (keep-contents editor)))
        (title "~A ready. ~D frames at 24 fps." name count))
      (title "Saved ~A" result)))

(defmethod ui:handle-action ((editor score-editor) (verb (eql :film-import)) event)
  (let ((value (ui:event-value event)))
    (case value
      ((:open :close) (setf (ui:control-state (ui:host editor) "import-footage") (eq value :open)))
      (:decode (begin-decode editor (selected-clip editor)))
      (t (when (film-job editor) (error "Wait for the current render to finish."))
         (begin-decode editor (import-film-source editor value))
         (setf (ui:control-state (ui:host editor) "import-footage") nil)))))

(defun import-footage-pane ()
  (studio-scroll "video-import"
    (list (studio-section "Import video")
          (studio-copy "Local MP4, WebM, MOV or MKV file. Up to two minutes.")
          (studio-copy "Press Return to add the original and decode it with FFmpeg at 24 fps, up to 720p.")
          (ui:text-field "" :id "film-path" :on-commit :film-import :width :grow :height 34)
          (ui:button "Cancel" :id "film-cancel-import" :on-activate :film-import :value :close :width :grow))))


(defun film-document ()
  (or *film-document* (and (boundp '*work*) *work* (document *work*))))

(defun film-scenes ()
  (let ((doc (film-document)))
    (when doc (loop for scene across (field doc "scenes") collect (list (identity-of scene) (label-of scene))))))

(defun shot-world (clip time)
  (let* ((id (film:visual clip :scene)) (key (resource:item-id clip))
         (previous (and *film-worlds* (gethash key *film-worlds*)))
         (reuse (and previous (<= (car previous) time)))
         (world (if reuse (cdr previous) (instantiate (film-document) id)))
         (step (- time (if reuse (car previous) 0))))
    (when (> step 120) (error "Seek within two minutes of the scene start."))
    (when (plusp step) (advance world step))
    (when *film-worlds* (setf (gethash key *film-worlds*) (cons time world)))
    world))

(defun shot-cameras (world)
  (loop for actor in (world-actors world) for path = (actor-path actor)
        when (equal "Camera" (actor-kind actor)) collect (list path path)))

(defun camera-setting (clip world seconds)
  (let* ((name (film:visual clip :camera)) (actor (and name (locate world name))))
    (cond (actor (multiple-value-bind (x y z yaw) (position-of actor)
                   (vector x z (property actor "span") yaw (* pi (/ (property actor "tilt") 180)) y)))
          (name (error "Missing camera ~A" name))
          (t (flet ((v (key) (film:visual clip key seconds)))
               (vector (v :camera-x) (v :camera-z) (v :span) (* pi (/ (v :yaw) 180)) (* pi (/ (v :tilt) 180)) (v :camera-y)))))))

(defmethod film:draw-picture ((kind (eql :scene)) name time width height alpha)
  (destructuring-bind (clip seconds) name
    (let* ((world (shot-world clip time)) (camera (camera-setting clip world seconds))
           (still (still:take-still world camera :width width :height height)))
      (cffi:with-foreign-object (pixels :uint32 (* width height))
        (loop for color across (still:still-colors still) for i from 0 do
          (setf (cffi:mem-aref pixels :uint32 i) (logior #xff000000 color)))
        (canvas:with-transform (:alpha alpha) (p:image p:*surface* pixels 0 0 width height 1))))))

(defmethod ui:handle-action ((editor score-editor) (verb (eql :film-scene)) event)
  (let* ((id (ui:event-value event)) (world (instantiate (film-document) id))
         (camera (first (first (shot-cameras world)))))
    (add-clip editor :sound nil :length 3 :visual (list :scene id :camera camera))))

(defun camera-fields (editor clip)
  (let* ((id (resource:item-id clip)) (scene (film:visual clip :scene)) (camera (film:visual clip :camera))
         (world (ignore-errors (instantiate (film-document) scene))))
    (append
     (list (studio-section "Camera")
           (ui:choice (film-scenes) scene :id "film-scene" :on-change :visual :subject (list id :scene) :width :grow)
           (when world
             (ui:choice (cons '(nil "Keyframed camera") (shot-cameras world)) camera
                        :id "film-camera" :on-change :visual :subject (list id :camera) :width :grow)))
     (unless camera
       (list (motion-row editor clip :camera-x "X" -10000 10000 "m")
             (motion-row editor clip :camera-y "Height" -10000 10000 "m")
             (motion-row editor clip :camera-z "Z" -10000 10000 "m")
             (motion-row editor clip :yaw "Yaw" -1440 1440 "deg")
             (motion-row editor clip :tilt "Tilt" -89 89 "deg")
             (motion-row editor clip :span "Span" 1 1000 "m"))))))

(defun source-label (clip)
  (let ((scene (film:visual clip :scene)) (name (score:clip-sound clip)))
    (cond (scene (let ((found (assoc scene (film-scenes) :test #'equal)))
                   (if found (title "~A / ~A" (second found) (or (film:visual clip :camera) "Camera"))
                       (title "Missing scene ~A" scene))))
          ((and name (film-source-message name)))
          ((footage-p clip) (if (ignore-errors (footage-count name)) (title "Video  ~A" (string-downcase name))
                                (title "Decode  ~A" (string-downcase name)))))))

(defun retime-clip (clip rate)
  (let ((ratio (/ (film:visual clip :speed) rate)))
    (film:set-visual clip :speed rate)
    (when (score:clip-length clip)
      (setf (score:clip-length clip) (* ratio (score:clip-length clip))
            (score:clip-fade-in clip) (* ratio (score:clip-fade-in clip))
            (score:clip-fade-out clip) (* ratio (score:clip-fade-out clip))))
    clip))

(defun track-length (clip seconds)
  (or (score:clip-length clip)
      (max 1/24 (/ (- seconds (score:clip-from clip)) (if (ignore-errors (score:heard-p clip)) (film:visual clip :speed) 1)))))

(defun add-film-source (editor name)
  (let* ((video (eq :video (resource:kind (resource:named name))))
         (count (and video (footage-count name))))
    (add-clip editor :sound name :length (when count (/ count 24)))))

(defun film-source-message (name)
  (let* ((resource (resource:named name)) (kind (resource:kind resource))
         (path (ignore-errors (resource:path resource))) (type (and path (pathname-type path))))
    (when (or (not (member kind '(:video :sound :voice :score :image :sprite :drawing)))
              (and (eq kind :video) path (not (ignore-errors (footage-format path)))))
      (title "Unsupported ~A  ~A" (string-upcase (or type kind)) (string-downcase name)))))

(defun film-clip-label (clip length)
  (let ((from (score:clip-from clip)) (speed (film:visual clip :speed)))
    (title "~A    ~,2F - ~,2F s~A" (clip-label clip) from (+ from (* speed length))
           (if (= speed 1) "" (title "   ~,2Fx" speed)))))

(defun film-source-details (editor clip)
  (let* ((from (score:clip-from clip)) (speed (film:visual clip :speed))
         (length (track-length clip (nth-value 1 (clip-peaks editor clip))))
         (now (+ from (* speed (min length (clip-position editor clip))))))
    (ui:column
     (list (studio-text (clip-label clip) "strong")
           (studio-text (title "Source ~,3F s    /    ~,3F - ~,3F s" now from (+ from (* speed length))) "body subtle"))
     :height 48 :width :grow)))

(defun film-key-rows (score clip)
  (when clip
    (let ((start (score:seconds score (score:clip-start clip))))
      (loop for (key value) on (score:clip-visual clip) by #'cddr
            when (consp value)
            collect (list key (string-capitalize (substitute #\Space #\- (symbol-name key)))
                          (loop for (local value) in (film:key-track clip key)
                                for at = (+ start local)
                                when (<= 0 local (film:span score clip))
                                  collect (list (list :film-key (resource:item-id clip) key local)
                                                at at (title "~A" value))))))))

(defun film-key-id-p (id)
  (and (consp id) (eq (first id) :film-key)))

(defun reposition-key (score clip key old at)
  (let* ((start (score:seconds score (score:clip-start clip)))
         (time (min (film:span score clip) (max 0 (- at start))))
         (keys (film:key-track clip key))
         (original (or (find old keys :test #'= :key #'first) (error "That key has changed."))))
    (unless (= old time)
      (when (find time keys :test #'= :key #'first) (error "A key already occupies that frame."))
      (film:set-key clip key time (second original) (third original))
      (film:set-key clip key old nil))
    (+ start time)))

(defun film-key-action (editor id &optional to)
  (destructuring-bind (tag name key local) id
    (declare (ignore tag))
    (let* ((score (contents editor)) (clip (clip-named editor name))
           (start (score:seconds score (score:clip-start clip)))
           (at (if to (reposition-key score clip key local (score:seconds score (film-beat editor to)))
                   (+ start local))))
      (stop-score editor)
      (when to (keep-contents editor))
      (move-head editor (score:beat-at score at)))))

(defun score-arrangement (editor)
  (let* ((score (contents editor)) (cut (eq :film (score-view editor)))
         (rows (append (score-tracks editor) (when cut (film-key-rows score (selected-clip editor)))))
         (size (+ 24 (* 34 (length rows))))
         (timeline (ui:timeline :id "arrangement" :tracks rows :length (score:seconds score)
                                :time (score:seconds score (min (editor-time editor) (score:score-beats score)))
                                :snap (if cut (frame-grid editor) (score:seconds score (editor-snap editor)))
                                :selected (or (active-pattern editor) (editor-clip editor))
                                :on-seek :seek :on-select :clip :on-move :move-clip :tall 34 :height size :width :grow)))
    (if (> size 180)
        (ui:box (list timeline) :id "score-tracks" :width :grow :height 180
                :style '(:overflow "scroll" :padding-right "12px" :flex-direction "column"))
        timeline)))

(defun edit-film-track (score clip start end)
  (let ((old (score:seconds score (score:clip-start clip))) (at (score:seconds score start)))
    (unless (< at end) (error "Keep at least one frame in the clip."))
    (if (and (>= at old) (<= end (+ old (film:span score clip))))
        (film:trim score clip start (score:beat-at score end))
        (progn
          (film:advance-cut clip (- at old))
          (setf (score:clip-start clip) start (score:clip-length clip) (- end at))))))
