(in-package #:lisp-graphics/studio/native)

(asdf:load-system :lisp-graphics/studio-pipeline)
(cache-shaders #+darwin t #-darwin nil)
(setf *engine-root* nil)
(defvar *profile* (unless (uiop:getenv "LGE_STUDIO_LINUX") (uiop:getenv "GUIX_ENVIRONMENT")))
#-darwin
(progn
  (setf *portable* (uiop:getenv "LGE_STUDIO_LINUX") *bundled-canvas* t)
  (load "native/studio/kit.lisp")
  (defvar *sdl-runtime* (when *portable* (kit-bytes "output/lisp-distribution/libSDL3.so.0")))
  (unless *portable*
    (let ((lib (truename (merge-pathnames "lib/" (uiop:ensure-directory-pathname (uiop:getenv "GUIX_ENVIRONMENT"))))))
      (push lib cffi:*foreign-library-directories*)
      (sb-alien:load-shared-object (merge-pathnames "libvulkan.so.1" lib))
      (setf gpu::*compiler* (namestring (truename (merge-pathnames "../bin/glslang" lib)))))))

(defparameter *built-from* (or (ignore-errors (uiop:run-program '("git" "rev-parse" "HEAD") :output '(:string :stripped t))) ""))
(defun render-workshop-cue (path index output)
  (let* ((board (checked-workshop (json:parse (uiop:read-file-string path))))
         (track (aref (field board "tracks") (parse-integer index)))
         (bytes (render-track track 0 nil)))
    (with-open-file (out output :direction :output :if-exists :error
                                :element-type '(unsigned-byte 8))
      (write-sequence bytes out))
    (format t "~&Rendered ~A (~D bytes)~%" (label-of track) (length bytes))))

(loop for (nil . template) in (studio:templates) do
  (dolist (name (studio:template-uses template)) (unless (search "browser" (string-downcase name)) (asdf:load-system name))))
(defun settle-systems ()
  "Keep every loaded system as it is in the saved image, where its source is not."
  (dolist (name (asdf:already-loaded-systems)) (asdf:register-immutable-system name)))
(settle-systems)

(defun studio-main ()
  (asdf:clear-configuration)
  (uiop:call-image-restore-hook)
  (handler-case
      (let* ((args (cdr sb-ext:*posix-argv*))
             (engine (uiop:getenv "LGE_ENGINE"))
             (*engine-root* (when engine (truename (uiop:ensure-directory-pathname engine))))
             (*studio-dir* (merge-pathnames "LGE/" (user-homedir-pathname))))
        (when (equal (first args) "--process")
          (studio::serve (let ((out (sb-posix:dup 1))) (sb-posix:dup2 2 1) out)))
        (when (equal (first args) "--tools") (apply #'handoff:serve (rest args)) (return-from studio-main))
        (when (equal (first args) "--check") (apply #'check:main (rest args)))
        (when (lisp-graphics/run/install:asked (make-instance 'lisp-graphics/run/install:installation :name "lge-studio" :title "LGE Studio" :category "Development;IDE") args) (return-from studio-main))
        (setf studio::*own-command* (lambda (task &rest arguments) (list* (namestring sb-ext:*runtime-pathname*) (title "--~(~A~)" task) arguments)))
        (when (equal (first args) "--ed")
          (return-from studio-main (run-studio args)))
        #+darwin
        (let ((bundle (uiop:ensure-directory-pathname (uiop:getenv "LGE_BUNDLE"))))
          (push (merge-pathnames "Frameworks/" bundle) cffi:*foreign-library-directories*))
        ;; The child runs only the trusted snapshot created by Export.
        #-darwin
        (when (and (= 4 (length args)) (equal (first args) "--bake-application"))
          (apply #'bake-application (rest args))
          (return-from studio-main))
        #-darwin
        (when (and (= 3 (length args)) (equal (first args) "--bake-canvas"))
          (let ((dir (uiop:ensure-directory-pathname (second args))))
            (bake-canvas (merge-pathnames "project.json" dir) (merge-pathnames "workshop.json" dir)
                         dir (third args)))
          (return-from studio-main))
        #-darwin
        (when *profile*
          (sb-posix:setenv "XDG_DATA_DIRS"
                           (format nil "~A:~A/share" (or (uiop:getenv "XDG_DATA_DIRS") "/usr/local/share:/usr/share")
                                   *profile*) 1))
        #-darwin
        (when *sdl-runtime*
          (with-baker-file *sdl-runtime* #'sb-alien:load-shared-object)
          (setf *sdl-runtime* nil))
        (cond ((and *cue-renderer* (= 4 (length args)) (equal (car args) "--render-cue"))
               (apply #'render-workshop-cue (cdr args)))
              (t (lisp-graphics/run/report:call-with-reports (lambda () (run-studio args)) :application "lge-studio" :revision *built-from*))))
    (error (e) (format *error-output* "~&Studio failed: ~A~%" e) (sb-ext:exit :code 1))))

;; The browser server brings in TLS. The offline editor opens no sockets.
(when (or *portable* (uiop:getenv "LGE_STUDIO_CORE"))
  (dolist (lib (copy-list sb-alien::*shared-objects*))
    (let ((file (sb-alien::shared-object-pathname lib)))
      (when (or (member (file-namestring file) '("libcrypto.so.3" "libssl.so.3") :test #'equal)
                (and (equal "dylib" (pathname-type file))
                     (or (search "libssl" (file-namestring file))
                         (search "libcrypto" (file-namestring file)))))
        (host:unload-shared-object file)))))

#+darwin
(sb-ext:save-lisp-and-die (or (uiop:getenv "LGE_STUDIO_CORE") (error "Use make studio-metal-package"))
                          :toplevel #'studio-main #+sb-core-compression :compression #+sb-core-compression t)
#-darwin
(sb-ext:save-lisp-and-die
 (ensure-directories-exist
  (format nil "output/lisp-distribution/lge-studio-~A~A"
          (if *cue-renderer* "collider-" "") (if *portable* "linux-x86_64" "guix")))
 :toplevel #'studio-main :executable t #+sb-core-compression :compression #+sb-core-compression t :save-runtime-options t)
