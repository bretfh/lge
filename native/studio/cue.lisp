(in-package #:lge2/studio/native)

;; An optional renderer consumes a snapshot. Project data cannot
;; select a program or load a plug-in. Only the UI thread ever calls SDL.
(export 'register-cue-renderer)
(defvar *cue-renderer* nil)
(defvar *cue-label* nil)
(defvar *cue-probe* nil)
(defvar *cue-task* nil)
(defun register-cue-renderer (label function &optional probe)
  "FUNCTION takes BPM, (voice gain notes) rows and a mute mask, mix keywords and FREEZE."
  (check-type label string)
  (check-type function function)
  (setf *cue-label* label *cue-renderer* function *cue-probe* probe))

(defun cue-parts (track)
  (loop for p across (field track "parts") collect
        (list (field p "voice") (field p "gain") (copy-seq (field p "notes")))))

(host:define-alien-routine "studio_cue_result" host:void
  (serial host:int) (bytes sys:system-area-pointer) (size host:int) (problem host:c-string))

(host:define-alien-routine "studio_bind_loop" host:void
  (index host:int) (bytes sys:system-area-pointer) (size host:int))

(defun bind-loops ()
  ;; Copy each PCM object once per loaded handle, never serialize it into
  ;; UI JSON. Missing media leaves the tracker audible and can be unfrozen.
  (let* ((tracks (field *workshop* "tracks"))
         (keys (map 'list (lambda (track) (field track "loop")) tracks))
         (current (cons *workshop-path* keys)))
    (unless (equal current *bound-loops*)
      (studio-bind-loop -1 (sys:int-sap 0) 0)
      (loop for track across tracks for i from 0 when (field track "loop") do
        (handler-case
            (let ((pcm (cue-audio track *workshop-path*)))
              (sys:with-pinned-objects (pcm)
                (studio-bind-loop i (sys:vector-sap pcm) (length pcm))))
          (error () (setf *problem* "Frozen cue missing or damaged. Restore audio/objects or select Use native."))))
      (setf *bound-loops* current))))

(defun render-track (track mask freeze)
  (funcall *cue-renderer* (field track "bpm") (cue-parts track) mask
           :room (field track "room" 27) :echo (field track "echo" 23)
           :width (field track "width" 100) :freeze freeze))

(defun audition-cue (request)
  (let* ((index (round (field request "index")))
         (track (aref (field (production-data) "tracks") index))
         (freeze (equal (field request "key") "freeze"))
         (mask (if freeze 0 (round (field request "mute"))))
         (serial (round (field request "serial" 0)))
         (revision *workshop-serial*))
    (assert (and *cue-renderer* (not *cue-task*)))
    (setf *cue-task*
          (sb-thread:make-thread
           (lambda ()
             (handler-case
                 (let ((bytes (render-track track mask freeze)))
                   (check-type bytes (simple-array (unsigned-byte 8) (*)))
                   (values serial bytes "" (and freeze index) revision))
               (error (e) (values serial nil (princ-to-string e) (and freeze index) revision))))
           :name "Studio cue render"))))

(defun poll-cue ()
  (when (and *cue-task* (not (sb-thread:thread-alive-p *cue-task*)))
    (multiple-value-bind (serial bytes problem index revision) (sb-thread:join-thread *cue-task*)
      (setf *cue-task* nil *refresh* t)
      (if index
          (handler-case
              (progn
                (unless bytes (error "~A" problem))
                (unless (= *workshop-serial* revision) (error "Workshop changed. Freeze the cue again."))
                (unless (= (length bytes) (* 4 (cue-frames (aref (field (production-data) "tracks") index))))
                  (error "Renderer returned an invalid stereo loop"))
                (fresh-workshop-text)
                (production-command
                 (object "key" "freeze" "index" index "value" (store-loop *workshop-path* bytes)))
                (note "Frozen stereo loop saved. Included in Game and Miser exports."))
            (error (e) (setf *problem* (princ-to-string e))))
          (sys:with-pinned-objects (bytes)
            (studio-cue-result serial (if bytes (sys:vector-sap bytes) (sys:int-sap 0))
                               (length bytes) problem))))))
