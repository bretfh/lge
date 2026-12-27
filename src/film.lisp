(defpackage #:lisp-graphics/film
  (:use #:cl)
  (:local-nicknames (#:score #:lisp-graphics/score) (#:canvas #:lisp-graphics/canvas) (#:p #:lisp-graphics/paint) (#:resource #:lisp-graphics/resource) (#:sprite #:lisp-graphics/sprite))
  (:documentation "Pictures, animated drawings and captions placed in a score, shown in time with its sound.")
  (:export #:visual #:set-visual #:key-track #:set-key #:draw #:effects #:composite #:draw-clip #:clip-content #:dissolve-p #:draw-picture #:span #:slip #:advance-cut #:trim #:split-clip #:move-group #:crossfade #:subtitles #:add-subtitles #:write-frames))
(in-package #:lisp-graphics/film)

(resource:register-kind :video :types '("mp4" "webm" "mov" "mkv"))

(defparameter *motion-properties*
  '(:x :y :turn :opacity :scale :mask-x :mask-y :mask-width :mask-height :brightness :contrast :saturation
    :camera-x :camera-y :camera-z :yaw :tilt :span))

(defun fitted (wide high width height)
  (let* ((scale (min (/ width wide) (/ height high))) (w (* wide scale)) (h (* high scale))) (values (/ (- width w) 2) (/ (- height h) 2) w h)))

(defgeneric draw-picture (kind name seconds width height alpha)
  (:documentation "Show the resource NAME as it is SECONDS into its clip. Write a method on a kind of resource to place it in a score.")
  (:method (kind name seconds width height alpha)
    (declare (ignore kind seconds))
    (multiple-value-bind (x y w h) (multiple-value-call #'fitted (p:picture-size name) width height) (canvas:image name x y :width w :height h :alpha alpha)))
  (:method ((kind (eql :sprite)) name seconds width height alpha)
    (let* ((sprite (resource:value name)) (wide (sprite:sprite-width sprite)) (high (sprite:sprite-height sprite)) (frame (sprite:frame-at sprite (floor (* 60 seconds)))))
      (multiple-value-bind (x y w h) (fitted wide high width height)
        (canvas:image name x y :width w :height h :region (list (* frame wide) 0 wide high) :nearest t :alpha alpha))))
  (:method ((kind (eql :score)) name seconds width height alpha)
    (canvas:with-transform (:alpha alpha) (draw name seconds 0 0 width height)))
  (:method ((kind (eql :sound)) name seconds width height alpha) (declare (ignore name seconds width height alpha)) nil))

(defun key-track (clip key)
  "The keys of a visual property in seconds since the current cut, including keys beyond the cut."
  (let* ((settings (score:clip-visual clip)) (track (getf settings key)) (origin (getf settings :origin 0)))
    (when (consp track)
      (loop for (time value curve) in track collect (list (- time origin) value (or curve :linear))))))

(defun visual (clip key &optional (seconds 0))
  "Sample a visual property of CLIP at SECONDS after its start."
  (let* ((settings (score:clip-visual clip))
         (value (getf settings key
                      (case key
                        ((:scale :opacity :mask-width :mask-height :contrast :saturation) 100)
                        ((:scene :camera :group) nil) (:mask :none) (:blend :over)
                        (:span 16) (:tilt 35) (:yaw 30) (:camera-y 1) (:speed 1) (:color #xffffff)
                        (:style :caption) (:size 5) (:face :mono) (t 0)))))
    (if (consp value) (score:key-value value (+ seconds (getf settings :origin 0))) value)))

(defun set-visual (clip key value)
  "Set one visual property, replacing any keys on it."
  (let ((settings (copy-list (score:clip-visual clip))))
    (setf (getf settings key) value (score:clip-visual clip) settings))
  clip)

(defun set-key (clip key seconds value &optional (curve :linear))
  "Set a motion key, or remove it with NIL. Removing the final key retains its value."
  (let* ((time (+ (visual clip :origin) seconds))
         (keys (getf (score:clip-visual clip) key))
         (rest (when (consp keys) (remove time (copy-list keys) :key #'first :test #'=))))
    (unless (and (member key *motion-properties*) (<= 0 seconds (or (score:clip-length clip) 100000)))
      (error "Choose a motion property and a moment inside the clip."))
    (set-visual clip key (cond (value (sort (cons (list time value curve) rest) #'< :key #'first))
                                (rest rest)
                                (t (visual clip key seconds))))))

(defun draw-title (clip text width height alpha)
  (let* ((caption (eq (visual clip :style) :caption))
         (size (* height (/ (visual clip :size) 100)))
         (face (ecase (visual clip :face) (:mono "Monospace") (:sans "Sans") (:bold "Sans Bold") (:serif "Serif")))
         (max-width (* 9/10 width)))
    (multiple-value-bind (w h) (p:extent p:*surface* text size face max-width)
      (let ((x (/ (- width w) 2)) (y (if caption (- height (* 5/4 h)) (/ (- height h) 2))))
        (if caption
            (canvas:box 0 (- height (* 3/2 h)) width (* 3/2 h) 0 (round (* 1/2 alpha)))
            (p:text p:*surface* text x (+ y (/ size 16)) 0 :size size :face face :width max-width :alpha (/ alpha 425)))
        (p:text p:*surface* text x y (visual clip :color) :size size :face face :width max-width :alpha (/ alpha 255))))))

(defgeneric effects (surface clip seconds width height paint)
  (:documentation "Paint one clip's picture and text with its local color and mask settings.")
  (:method (surface clip seconds width height paint)
    (declare (ignore surface clip seconds width height)) (funcall paint)))

(defgeneric clip-content (clip seconds width height alpha)
  (:documentation "Render the picture and title before applying whole-layer opacity or transitions.")
  (:method ((clip score:clip) seconds width height alpha)
    (let* ((name (score:clip-sound clip)) (text (score:clip-text clip))
           (x (* width (+ 1/2 (/ (visual clip :x seconds) 100))))
           (y (* height (+ 1/2 (/ (visual clip :y seconds) 100)))))
      (when (plusp alpha)
        (canvas:with-transform (:x x :y y :turn (visual clip :turn seconds) :scale (/ (visual clip :scale seconds) 100))
          (canvas:with-transform (:x (/ width -2) :y (/ height -2))
            (effects p:*surface* clip seconds width height
              (lambda ()
                (let ((time (+ (* seconds (visual clip :speed)) (score:clip-from clip))))
                  (cond ((visual clip :scene) (draw-picture :scene (list clip seconds) time width height alpha))
                        (name
                         (let ((kind (resource:kind (resource:named name))))
                           (unless (member kind '(:voice :sound)) (draw-picture kind name time width height alpha))))))
                (when (plusp (length text)) (draw-title clip text width height alpha))))))))))

(defgeneric draw-clip (clip seconds width height alpha)
  (:documentation "Show CLIP as it is SECONDS after its start, its picture first and its title over it.")
  (:method ((clip score:clip) seconds width height alpha)
    (clip-content clip seconds width height (round (* alpha (/ (visual clip :opacity seconds) 100))))))

(defgeneric composite (surface layers width height)
  (:documentation "Combine the visible LAYERS in track order using the blend modes supported by SURFACE.")
  (:method (surface layers width height)
    (declare (ignore surface))
    (loop for (clip into level) in layers do (draw-clip clip into width height (round (* 255 level))))))

(defun span (score clip)
  "The visible length in seconds. Unbounded pictures last through the final beat."
  (or (score:clip-length clip) (- (score:seconds score) (score:seconds score (score:clip-start clip)))))

(defvar *drawing-score* nil)

(defun dissolve-p (left right)
  "Whether consecutive visible layers form a crossfade on a single track of the current film."
  (when (and *drawing-score* left right)
    (let* ((a (first left)) (b (first right)) (duration (score:clip-fade-out a)))
      (and (plusp duration) (= duration (score:clip-fade-in b))
           (< (score:clip-start a) (score:clip-start b))
           (< (abs (- (+ (third left) (third right)) 1)) 1/100000)
           (< (abs (- (span *drawing-score* a) (second left) (- duration (second right)))) 1/100000)
           (some (lambda (part)
                   (and (member a (score:part-clips part)) (member b (score:part-clips part))))
                 (score:score-parts *drawing-score*))))))

(defun draw (score seconds x y width height)
  "Show what a score or a resource holds SECONDS into its play, later parts on top, in a rectangle of the surface being painted."
  (let* ((score (if (typep score 'score:score) score (resource:value score)))
         (*drawing-score* score))
    (canvas:with-clip (x y width height)
      (canvas:with-transform (:x x :y y)
        (composite p:*surface* (score:showing score seconds) width height)))))

(defun slip (clip seconds)
  "Move the source window by SECONDS, keeping its cut points on the score."
  (let ((from (+ (score:clip-from clip) seconds)))
    (when (minusp from) (error "The source starts at zero."))
    (setf (score:clip-from clip) from))
  clip)

(defun advance-cut (clip seconds)
  "Shift source time and motion curves together when the left edge is dragged."
  (when (some (lambda (key) (consp (getf (score:clip-visual clip) key))) *motion-properties*)
    (set-visual clip :origin (max 0 (+ (visual clip :origin) seconds))))
  (slip clip (max (- (score:clip-from clip)) (* (visual clip :speed) seconds))))

(defun trim (score clip start end)
  "Keep the interval from START to END, in beats, retaining the corresponding source offset."
  (let* ((offset (- (score:seconds score start) (score:seconds score (score:clip-start clip))))
         (length (- (score:seconds score end) (score:seconds score start))))
    (unless (and (<= (score:clip-start clip) start) (< start end) (<= (+ offset length) (+ (span score clip) 1/100000)))
      (error "Choose two points inside this clip."))
    (advance-cut clip offset)
    (setf (score:clip-start clip) start (score:clip-length clip) length
          (score:clip-fade-in clip) (min length (score:clip-fade-in clip))
          (score:clip-fade-out clip) (min length (score:clip-fade-out clip))))
  clip)

(defun split-clip (score part clip beat)
  "Cut CLIP at BEAT. Keep its ID on the left, and return the new right half."
  (let* ((place (member clip (score:part-clips part)))
         (left (- (score:seconds score beat) (score:seconds score (score:clip-start clip))))
         (right (- (span score clip) left)))
    (unless (and place (plusp left) (plusp right)) (error "Move the playhead inside the clip."))
    (when (or (< left (score:clip-fade-in clip)) (< right (score:clip-fade-out clip)))
      (error "Cut outside the fade to keep the transition intact."))
    (let ((copy (resource:duplicate clip)))
      (advance-cut copy left)
      (setf (score:clip-start copy) beat (score:clip-length copy) right (score:clip-fade-in copy) 0
            (score:clip-length clip) left (score:clip-fade-out clip) 0
            (rest place) (cons copy (rest place)))
      copy)))

(defun move-group (score clips seconds)
  "Move a group by SECONDS, preserving synchronization across tempo changes."
  (let ((starts (loop for clip in clips collect (+ seconds (score:seconds score (score:clip-start clip))))))
    (unless (every (lambda (at) (and (<= 0 at) (< at (score:seconds score)))) starts)
      (error "Moving this group would place a clip outside the score."))
    (loop for clip in clips for at in starts do (setf (score:clip-start clip) (score:beat-at score at))))
  clips)

(defun crossfade (score left right seconds)
  "Overlap RIGHT with the end of LEFT for SECONDS using the score's picture and sound fades."
  (let* ((start (score:seconds score (score:clip-start left)))
         (end (+ start (span score left))))
    (unless (and (< (score:clip-start left) (score:clip-start right)) (< 0 seconds (span score left))
                 (< seconds (span score right)) (<= end (score:seconds score)))
      (error "Use two successive clips longer than the fade and within the score."))
    (setf (score:clip-start right) (score:beat-at score (- end seconds))
          (score:clip-fade-out left) seconds (score:clip-fade-in right) seconds))
  right)

(defun subtitle-clock (seconds)
  (let ((ms (round (* seconds 1000))))
    (format nil "~2,'0D:~2,'0D:~2,'0D,~3,'0D" (floor ms 3600000) (mod (floor ms 60000) 60)
            (mod (floor ms 1000) 60) (mod ms 1000))))

(defun subtitle-time (clock)
  (unless (and (= 12 (length clock)) (char= #\: (char clock 2) (char clock 5)) (char= #\, (char clock 8)))
    (error "Expected HH:MM:SS,mmm in ~S." clock))
  (flet ((number (from to)
           (unless (every #'digit-char-p (subseq clock from to)) (error "Invalid subtitle time ~S." clock))
           (parse-integer clock :start from :end to)))
    (let ((m (number 3 5)) (s (number 6 8)))
      (unless (and (< m 60) (< s 60)) (error "Invalid subtitle time ~S." clock))
      (+ (* 3600 (number 0 2)) (* 60 m) s (/ (number 9 12) 1000)))))

(defun subtitles (score)
  "SubRip text for all captioned clips on SCORE, in time order."
  (let ((clips (loop for part in (score:score-parts score)
                     append (loop for c in (score:part-clips part)
                                  when (and (eq :caption (visual c :style)) (plusp (length (score:clip-text c)))) collect c))))
    (with-output-to-string (out)
      (loop for c in (stable-sort clips #'< :key #'score:clip-start) for i from 1
            for start = (score:seconds score (score:clip-start c))
            do (format out "~D~%~A --> ~A~%~A~%~%" i (subtitle-clock start)
                       (subtitle-clock (+ start (span score c))) (score:clip-text c))))))

(defun add-subtitles (score part text)
  "Append SubRip TEXT as editable caption clips to PART. Validate every cue before changing the track."
  (let ((clips nil))
    (with-input-from-string (stream text)
      (flet ((line () (let ((s (read-line stream nil))) (when s (string-right-trim '(#\Return) s)))))
        (loop for index = (line) while index when (plusp (length index)) do
          (unless (every #'digit-char-p index) (error "Expected a subtitle number, found ~S." index))
          (let* ((times (line)) (arrow (search " --> " times)))
            (unless arrow (error "Missing time range on subtitle ~A." index))
            (let ((from (subtitle-time (subseq times 0 arrow))) (to (subtitle-time (subseq times (+ arrow 5))))
                  (words (loop for row = (line) while (plusp (length row)) collect row)))
              (unless (and words (< from to) (<= to (+ 1/2000 (score:seconds score))))
                (error "Subtitle ~A needs text and a range inside the score." index))
              (push (make-instance 'score:clip :sound nil :start (score:beat-at score from)
                                   :length (- to from) :text (format nil "~{~A~^~%~}" words)) clips))))))
    (unless clips (error "Copy subtitles in SRT format first."))
    (setf clips (nreverse clips) (score:part-clips part) (append (score:part-clips part) clips))
    clips))

(defun write-frames (score directory &key (from 0) (to (score:score-beats score)) still (fps 24)
                                            (width 1280) (height 720) progress)
  "Write a new folder of numbered PNGs and the matching stereo mix from FROM up to TO beats.
With STILL write just the picture at FROM. Call PROGRESS with completed and total frames."
  (let ((folder (uiop:ensure-directory-pathname directory)))
    (when (probe-file folder) (error "Film output already exists at ~A." folder))
    (unless (and (typep fps '(integer 1 240)) (typep width '(integer 1 8192)) (typep height '(integer 1 8192))
                 (<= 0 from (score:score-beats score)) (or still (and (< from to) (<= to (score:score-beats score)))))
      (error "Check the frame size, rate and beat range."))
    (let* ((start (score:seconds score from))
           (count (if still 1 (ceiling (* fps (- (score:seconds score to) start)))))
           (p:*surface* (p:make width height)))
      (unwind-protect
           (progn
             (ensure-directories-exist folder)
             (unless still
               (let ((mix (score:render score)))
                 (score:write-wav (subseq mix (* 2 (round (* score:+rate+ start)))
                                             (* 2 (round (* score:+rate+ (score:seconds score to)))))
                                  (merge-pathnames "mix.wav" folder))))
             (dotimes (i count)
               (when progress (funcall progress i count))
               (canvas:box 0 0 width height 0)
               (draw score (+ start (/ i fps)) 0 0 width height)
               (p:png (p:pixels p:*surface*) width height (merge-pathnames (format nil "frame-~6,'0D.png" i) folder)))
             (when progress (funcall progress count count))
             (values folder count))
        (p:dispose p:*surface*)))))
