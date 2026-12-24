;;; Optional Studio audition bank. No server is started when this file loads.
(defpackage #:lisp-graphics/studio/collider
  (:use #:cl #:sc)
  (:export #:render-cue #:server-program))
(in-package #:lisp-graphics/studio/collider)

;; Score voices write to a private stereo bus. Keep one room running across
;; all notes, including rests, and leave the master last in the node tree.
(defparameter *bank*
  (list
   (defsynth glass ((hz 440) (amp 0.1) (pan 0))
     (let* ((body (env-gen.kr (perc 0.004 1.8 1 -5) :act :free))
            (strike (env-gen.kr (perc 0.001 0.21)))
            (bell (sin-osc.ar hz (sin-osc.ar (* 2.71 hz) 0 (* 2.7 strike)))))
       (out.ar 16 (pan2.ar (+ bell (sin-osc.ar (* 2.003 hz) 0 0.21)) pan (* amp body)))))
   (defsynth silk ((hz 440) (amp 0.1) (pan 0))
     (let* ((bow (env-gen.kr (perc 0.27 2.7 1 -2) :act :free))
            (pair (+ (var-saw.ar (* hz 0.996) 0 0.39)
                     (var-saw.ar (* hz 1.004) 0.22 0.45))))
       (out.ar 16 (pan2.ar (rlpf.ar pair (+ 380 (* 2100 bow)) 0.65) pan (* amp bow 0.65)))))
   (defsynth keel ((hz 110) (amp 0.1) (pan 0))
     (let* ((pluck (env-gen.kr (perc 0.009 0.7) :act :free))
            (reed (rlpf.ar (var-saw.ar hz 0 0.18) (+ (* hz 2) (* 920 pluck)) 0.54)))
       (out.ar 16 (pan2.ar (+ reed (sin-osc.ar hz 0 0.6)) pan (* amp 0.95 pluck)))))
   (defsynth thump ((hz 55) (amp 0.1) (pan 0))
     (let* ((hit (env-gen.kr (perc 0.002 0.45 1 -6) :act :free))
            (drum (sin-osc.ar (* hz (x-line.kr 4 1 0.061)))))
       (out.ar 16 (pan2.ar drum pan (* amp hit 1.9)))))
   (defsynth spray ((hz 440) (amp 0.1) (pan 0))
     (rand-seed.ir 1 721)
     (let ((air (env-gen.kr (perc 0.002 0.18) :act :free)))
       (out.ar 16 (pan2.ar (hpf.ar (white-noise.ar) (+ 2800 hz)) pan (* amp air 0.71)))))
   (defsynth tide ((hz 440) (amp 0.1) (pan 0))
     (let* ((swell (env-gen.kr (perc 0.15 1.7 1 -2.5) :act :free))
            (wind (sin-osc.ar (* hz (sin-osc.kr 4.6 0 0.004 1))
                              (sin-osc.ar (* hz 2.01) 0 (* 0.56 swell)))))
       (out.ar 16 (pan2.ar wind pan (* amp swell)))))
   (defsynth room ((echo 0.3) (wetness 0.27) (bounce 0.23))
     (destructuring-bind (l r) (in.ar 16 2)
       (let ((wet (freeverb2.ar (+ l (comb-l.ar r 0.8 echo 1.45 bounce))
                                (+ r (comb-l.ar l 0.8 (* 0.75 echo) 1.3 bounce))
                                :mix wetness :room 0.8 :damp 0.46)))
         (out.ar 0 (limiter.ar wet 0.87 0.008)))))))

;; Use cl-collider's encoders directly so we can render entirely in memory,
;; keep stable event order and avoid deriving temporary names from user paths.
(defun write-score (stream bpm parts mute room echo width freeze)
  (flet ((bundle (time messages)
           (let ((bytes (sc-osc::encode-bundle messages (round (* time (ash 1 32))))))
             ;; scsynth 3.14 reads NRT packets into an 8192-byte buffer.
             (assert (<= (length bytes) 8192))
             (write-sequence (osc::encode-int32 (length bytes)) stream)
             (write-sequence bytes stream))))
    (let ((step (if freeze (/ (floor 1440000 bpm) 48000) (/ 30 bpm))))
      (dolist (patch *bank*) (bundle 0 (list "/d_recv" (sc::encode-synthdef patch))))
      (bundle 1/100 (list "/s_new" "room" 100 1 0 "echo" (float step 1.0)
                           "wetness" (* 0.01 room) "bounce" (* 0.01 echo)))
      ;; Warm the reverb for one pass before sampling a loop.
      (dotimes (i (if freeze 65 32))
        (loop for (voice gain notes) in parts for part from 0
              for key = (aref notes (mod i 32))
              when (and (plusp key) (plusp gain) (not (logbitp part mute))) do
                (bundle (+ 1/50 (* i step))
                        (list "/s_new" (sc::name (nth voice *bank*)) -1 0 0
                              "hz" (* 440.0 (expt 2.0 (/ (- key 69) 12)))
                              "amp" (* gain 0.0033)
                              "pan" (* width 0.01 (aref #(-0.32 0.38 0.0 0.0 0.48 -0.4) voice))))))
      ;; Stop even the long-lived room before the server unloads its UGens.
      (bundle (if freeze (+ 1/8 (* 64 step)) (+ 3 (* 32 step))) '("/g_freeAll" 0)))))

(sb-alien:define-alien-routine "memfd_create" sb-alien:int
  (name sb-alien:c-string) (flags sb-alien:unsigned-int))

(defun scratch-stream ()
  (let ((fd (memfd-create "studio-cue" 1)))
    (when (minusp fd) (error "Cannot allocate cue buffer"))
    (sb-sys:make-fd-stream fd :input t :output t :element-type '(unsigned-byte 8)
                              :auto-close t)))

(defun fd-name (stream)
  (format nil "/proc/~D/fd/~D" (sb-unix:unix-getpid) (sb-sys:fd-stream-fd stream)))

(defun executable-p (path)
  (and path (plusp (length path)) (char= (char path 0) #\/)
       (ignore-errors (and (uiop:file-exists-p path)
                           (zerop (sb-posix:access path sb-posix:x-ok))))))

(defun server-program ()
  "Only audition and freezing need scsynth. Never look up commands in project data."
  (let ((override (uiop:getenv "LGE_SCSYNTH")))
    (cond (override (when (executable-p override) override))
          ((and (not lisp-graphics/studio/native::*portable*) (executable-p *sc-synth-program*)) *sc-synth-program*)
          (t (loop for dir in (uiop:split-string (or (uiop:getenv "PATH") "") :separator ":")
                   for path = (concatenate 'string dir "/scsynth")
                   when (and (plusp (length dir)) (executable-p path)) return path)))))

(defun run-server (args)
  (let* ((server (or (server-program)
                     (error "Install scsynth or set LGE_SCSYNTH to its absolute path. Native playback remains available.")))
         (plugins (or (uiop:getenv "LGE_SC_PLUGINS")
                      (and (equal server *sc-synth-program*) (first *sc-plugin-paths*))))
         (options (append '("-D" "0" "-R" "0" "-V" "-1")
                          (when plugins (list "-U" plugins)) args)))
    (with-open-stream (log (scratch-stream))
      (let ((proc (sb-ext:run-program server options :wait nil :output log :error :output)))
        (unwind-protect
             (progn
               (loop repeat 1500 while (sb-ext:process-alive-p proc) do (sleep 0.01))
               (when (sb-ext:process-alive-p proc) (error "scsynth timed out after 15 seconds"))
               (with-open-file (in (fd-name log) :external-format :utf-8)
                 (let ((text (uiop:slurp-stream-string in)))
                   (unless (and (eq :exited (sb-ext:process-status proc))
                                (zerop (sb-ext:process-exit-code proc))
                                (not (search "FAILURE" text)) (not (search "ERROR" text)))
                     (error "scsynth failed. Check the standard plug-ins or LGE_SC_PLUGINS. ~A"
                            (subseq text 0 (min 300 (length text))))))))
          (when (sb-ext:process-alive-p proc) (sb-ext:process-kill proc 9))
          (sb-ext:process-wait proc)
          (sb-ext:process-close proc))))))

(defun loop-pcm (in bpm)
  ;; Exactly the same number of sample frames as 32 native tracker steps.
  ;; Blend the last 10 ms with the preceding pass just before its downbeat.
  (let* ((frames (* 32 (floor 1440000 bpm)))
         (fade 480)
         (start (+ frames 960))
         (out (make-array (* 4 frames) :element-type '(unsigned-byte 8)))
         (prev (make-array (* 4 fade) :element-type '(unsigned-byte 8))))
    (file-position in (* 4 (- start fade)))
    (assert (= (length prev) (read-sequence prev in)))
    (assert (= (length out) (read-sequence out in)))
    (flet ((sample (v i) (let ((n (+ (aref v i) (ash (aref v (1+ i)) 8))))
                           (if (> n 32767) (- n 65536) n))))
      (loop for i from 0 below (length prev) by 2
            for j = (+ i (- (length out) (length prev)))
            for blend = (1+ (floor i 4))
            for value = (round (+ (* (- fade blend) (sample out j)) (* blend (sample prev i))) fade)
            do (setf (aref out j) (ldb (byte 8 0) value)
                     (aref out (1+ j)) (ldb (byte 8 8) value))))
    out))

(defun render-cue (bpm parts mute &key (room 27) (echo 23) (width 100) freeze)
  (with-open-stream (score (scratch-stream))
    (with-open-stream (audio (scratch-stream))
      (write-score score bpm parts mute room echo width freeze)
      (finish-output score)
      (run-server (list "-o" "2" "-i" "0" "-N" (fd-name score) "_" (fd-name audio)
                        "48000" (if freeze "RAW" "WAV") "int16"))
      (with-open-file (in (fd-name audio) :element-type '(unsigned-byte 8))
        (unless (<= 192000 (file-length in) 10000000)
          (error "Invalid scsynth output length"))
        (if freeze (loop-pcm in bpm)
            (let ((bytes (make-array (file-length in) :element-type '(unsigned-byte 8))))
              (assert (= (length bytes) (read-sequence bytes in)))
              bytes))))))
