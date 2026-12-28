(require :asdf)
(asdf:load-system :lisp-graphics/studio)
(asdf:load-system :lisp-graphics/studio-pipeline)
#+linux (dolist (name '(:lisp-graphics/deploy :lisp-graphics/app-browser)) (asdf:load-system name))
#+linux (uiop:symbol-call :lisp-graphics/browser-scene :ensure-client)
(in-package #:lisp-graphics/studio/app)

(defvar *target* (first (uiop:command-line-arguments)))
(cache-shaders #+darwin t #-darwin nil)
(defparameter *built-from* (or (ignore-errors (uiop:run-program '("git" "rev-parse" "HEAD") :output '(:string :stripped t))) ""))

(loop for (nil . template) in (studio:templates) do
  (dolist (name (studio:template-uses template)) (unless (search "browser" (string-downcase name)) (asdf:load-system name))))
(dolist (name (asdf:already-loaded-systems)) (asdf:register-immutable-system name))

(defun open-libraries ()
  #+darwin (push (merge-pathnames "Frameworks/" (uiop:ensure-directory-pathname (uiop:getenv "LGE_BUNDLE"))) cffi:*foreign-library-directories*))

(defun studio-main ()
  (asdf:clear-configuration)
  (uiop:call-image-restore-hook)
  (handler-case
      (destructuring-bind (&optional task &rest more &aux (arguments (lisp-graphics/introspection:arguments))) (lisp-graphics/introspection:arguments)
        (setf *studio-dir* (merge-pathnames "LGE/" (user-homedir-pathname))
              studio::*own-command* (lambda (task &rest arguments) (list* (lisp-graphics/introspection:own-program) (title "--~(~A~)" task) arguments)))
        #+linux (setf (symbol-value (uiop:find-symbol* :*shipped-client* :lisp-graphics/browser-scene)) (merge-pathnames "client/" (uiop:pathname-directory-pathname (lisp-graphics/introspection:own-program))))
        (cond ((equal task "--process") (studio::serve (let ((out (lisp-graphics/files:duplicate-descriptor 1))) (lisp-graphics/files:duplicate-descriptor 2 1) out)))
              ((equal task "--tools") (apply #'handoff:serve more))
              ((equal task "--check") (apply #'check:main more))
              ((equal task "--bake") (apply #'packaging:bake more))
              ((equal task "--program") (load "load.lisp"))
              ((lisp-graphics/run/install:asked (make-instance 'lisp-graphics/run/install:installation :name "lge-studio" :title "LGE Studio" :category "Development;IDE") arguments))
              (t (open-libraries)
                 (lisp-graphics/run/report:call-with-reports (lambda () (run-studio arguments)) :application "lge-studio" :revision *built-from*))))
    (error (e) (format *error-output* "~&Studio failed: ~A~%" e) (lisp-graphics/introspection:quit 1))))

(dolist (lib (copy-list sb-alien::*shared-objects*))
  (let ((name (file-namestring (sb-alien::shared-object-pathname lib))))
    (when (or (search "libcrypto" name) (search "libssl" name)) (sb-alien:unload-shared-object (sb-alien::shared-object-pathname lib)))))

#+linux
(uiop:run-program (list "cp" "-R" (uiop:native-namestring (uiop:symbol-call :lisp-graphics/build/client :root)) (uiop:native-namestring (merge-pathnames "client" (uiop:pathname-directory-pathname (merge-pathnames *target*))))))
#+linux
(uiop:symbol-call :lisp-graphics/deploy :save *target* #'studio-main)
#+darwin
(apply #'sb-ext:save-lisp-and-die *target* :toplevel #'studio-main
       #+sb-core-compression :compression #+sb-core-compression t nil)
