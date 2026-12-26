(require :asdf)
(asdf:load-system :lisp-graphics/studio)
(asdf:load-system :lisp-graphics/studio-pipeline)
(in-package #:lisp-graphics/studio/native)

(cache-shaders #+darwin t #-darwin nil)
#-darwin (setf packaging:*platforms* '("linux-x86_64"))
#-darwin (packaging:load-kit)
#-darwin (setf packaging:*lisp* :miser)
(defvar *sdl-runtime* #-darwin (alexandria:read-file-into-byte-vector "output/release/libSDL3.so.0"))
(defparameter *built-from* (or (ignore-errors (uiop:run-program '("git" "rev-parse" "HEAD") :output '(:string :stripped t))) ""))

(loop for (nil . template) in (studio:templates) do
  (dolist (name (studio:template-uses template)) (unless (search "browser" (string-downcase name)) (asdf:load-system name))))
(dolist (name (asdf:already-loaded-systems)) (asdf:register-immutable-system name))

(defun open-libraries ()
  #+darwin (push (merge-pathnames "Frameworks/" (uiop:ensure-directory-pathname (uiop:getenv "LGE_BUNDLE"))) cffi:*foreign-library-directories*)
  (when *sdl-runtime* (packaging:call-with-file (shiftf *sdl-runtime* nil) #'sb-alien:load-shared-object)))

(defun studio-main ()
  (asdf:clear-configuration)
  (uiop:call-image-restore-hook)
  (handler-case
      (destructuring-bind (&optional task &rest more &aux (arguments (rest sb-ext:*posix-argv*))) (rest sb-ext:*posix-argv*)
        (setf *studio-dir* (merge-pathnames "LGE/" (user-homedir-pathname))
              studio::*own-command* (lambda (task &rest arguments) (list* (namestring sb-ext:*runtime-pathname*) (title "--~(~A~)" task) arguments)))
        (cond ((equal task "--process") (studio::serve (let ((out (sb-posix:dup 1))) (sb-posix:dup2 2 1) out)))
              ((equal task "--tools") (apply #'handoff:serve more))
              ((equal task "--check") (apply #'check:main more))
              ((equal task "--bake") (apply #'packaging:bake more))
              ((lisp-graphics/run/install:asked (make-instance 'lisp-graphics/run/install:installation :name "lge-studio" :title "LGE Studio" :category "Development;IDE") arguments))
              (t (open-libraries)
                 (lisp-graphics/run/report:call-with-reports (lambda () (run-studio arguments)) :application "lge-studio" :revision *built-from*))))
    (error (e) (format *error-output* "~&Studio failed: ~A~%" e) (sb-ext:exit :code 1))))

(dolist (lib (copy-list sb-alien::*shared-objects*))
  (let ((name (file-namestring (sb-alien::shared-object-pathname lib))))
    (when (or (search "libcrypto" name) (search "libssl" name)) (host:unload-shared-object (sb-alien::shared-object-pathname lib)))))

(apply #'sb-ext:save-lisp-and-die (first (uiop:command-line-arguments)) :toplevel #'studio-main
       #+sb-core-compression :compression #+sb-core-compression t
       #+darwin nil #-darwin '(:executable t :save-runtime-options t))
