(in-package #:lge2/studio/native)

;; Carry the SDL host inside the image and load it from an anonymous Linux
;; file descriptor. No writable installation directory or extracted .so.
(setf *portable* (uiop:getenv "LGE_STUDIO_LINUX") *bundled-canvas* t)
(load "native/studio/kit.lisp")

(defvar *library* (alexandria:read-file-into-byte-vector
                    (if *portable* "output/studio-native/build/portable.so"
                        "output/studio-native/build/studio.so")))

(defun mount-library ()
  (let ((fd (memfd-create "lge-studio" 1)))
    (when (minusp fd) (error "Cannot create an in-memory SDL library"))
    (with-open-stream (stream (sys:make-fd-stream fd :output t :element-type '(unsigned-byte 8)
                                                  :auto-close t))
      (write-sequence *library* stream)
      (finish-output stream)
      (host:load-shared-object (format nil "/proc/self/fd/~D" fd)))
    (setf *library* nil)))

(defun smoke-test ()
  (frame) (frame)
  (dispatch (object "op" "evaluate" "value" "(+ 40 2)"))
  (assert (search "42" *console*))
  (search-help "instantiate")
  (assert (plusp (length *help*)))
  (dispatch (object "op" "run"))
  (loop repeat 5 do (frame))
  (dispatch (object "op" "stop"))
  (frame)
  (format t "~&PASS packaged Studio, embedded example, console, API search, play and stop~%"))

(defun render-workshop-cue (path index output)
  (let* ((board (checked-workshop (json:parse (uiop:read-file-string path))))
         (track (aref (field board "tracks") (parse-integer index)))
         (bytes (render-track track 0 nil)))
    (with-open-file (out output :direction :output :if-exists :error
                                :element-type '(unsigned-byte 8))
      (write-sequence bytes out))
    (format t "~&Rendered ~A (~D bytes)~%" (label-of track) (length bytes))))

(defun studio-main ()
  (handler-case
      (let* ((args (cdr sb-ext:*posix-argv*))
             (engine (uiop:getenv "LGE_ENGINE"))
             (*engine-root* (when engine (truename (uiop:ensure-directory-pathname engine))))
             (*studio-dir* (merge-pathnames "LGE/" (user-homedir-pathname))))
        ;; The child runs only the trusted snapshot created by Export.
        (when (and (= 3 (length args)) (equal (first args) "--bake-canvas"))
          (let ((dir (uiop:ensure-directory-pathname (second args))))
            (bake-canvas (merge-pathnames "project.json" dir) (merge-pathnames "workshop.json" dir)
                         dir (third args)))
          (return-from studio-main))
        (mount-library)
        (cond ((and *cue-renderer* (= 4 (length args)) (equal (car args) "--render-cue"))
               (apply #'render-workshop-cue (cdr args)))
              ((equal args '("--self-test"))
               (sb-int:with-float-traps-masked (:invalid :divide-by-zero :overflow :underflow :inexact)
                 (start :path "unused-test-project.json" :check #'smoke-test)))
              ((or (null args) (equal args '("--jester"))) (run-studio args))
              (t (error "Usage: Studio [--jester | --self-test~A]"
                        (if *cue-renderer* " | --render-cue WORKSHOP INDEX NEW.wav" "")))))
    (error (e) (format *error-output* "~&Studio failed: ~A~%" e) (sb-ext:exit :code 1))))

;; The browser server brings in TLS. The offline editor opens no sockets.
(when *portable*
  (dolist (lib (copy-list sb-alien::*shared-objects*))
    (let ((file (sb-alien::shared-object-pathname lib)))
      (when (member (file-namestring file) '("libcrypto.so.3" "libssl.so.3") :test #'equal)
        (host:unload-shared-object file)))))

(sb-ext:save-lisp-and-die (cond ((and *cue-renderer* *portable*) "output/studio-native/dist/lge-studio-collider-linux-x86_64")
                               (*cue-renderer* "output/studio-native/dist/lge-studio-collider-guix")
                               (*portable* "output/studio-native/dist/lge-studio-linux-x86_64")
                               (t "output/studio-native/dist/lge-studio-guix"))
                          :toplevel #'studio-main :executable t :compression t
                          :save-runtime-options t)
