(require :asdf)
(asdf:load-system :lisp-graphics/studio)
(asdf:load-system :lisp-graphics/studio-pipeline)
#+miser (require "miser-prof")
#+(and sbcl linux) (dolist (name '(:lisp-graphics/deploy :lisp-graphics/app-browser)) (asdf:load-system name))
#+(and sbcl linux) (uiop:symbol-call :lisp-graphics/browser-scene :ensure-client)
(in-package #:lisp-graphics/studio/native)

(defvar *target* (first (uiop:command-line-arguments)))
(cache-shaders #+darwin t #-darwin nil)
#+miser (setf packaging:*platforms* '("linux-x86_64"))
#+miser (packaging:load-kit :engine nil)
#+miser (defvar *sdl-runtime* (alexandria:read-file-into-byte-vector "output/release/libSDL3.so.0"))
(defparameter *built-from* (or (ignore-errors (uiop:run-program '("git" "rev-parse" "HEAD") :output '(:string :stripped t))) ""))

(loop for (nil . template) in (studio:templates) do
  (dolist (name (studio:template-uses template)) (unless (search "browser" (string-downcase name)) (asdf:load-system name))))
(dolist (name (asdf:already-loaded-systems)) (asdf:register-immutable-system name))

(defun open-libraries ()
  #+darwin (push (merge-pathnames "Frameworks/" (uiop:ensure-directory-pathname (uiop:getenv "LGE_BUNDLE"))) cffi:*foreign-library-directories*)
  #+miser (when *sdl-runtime* (packaging:call-with-file (shiftf *sdl-runtime* nil) #'cffi:load-foreign-library)))

#+miser
(defvar *own-methods*
  (let ((found nil))
    (do-all-symbols (name found)
      (dolist (each (list name `(setf ,name)))
        (when (and (fboundp each) (typep (fdefinition each) 'generic-function))
          (dolist (method (closer-mop:generic-function-methods (fdefinition each)))
            (let ((path (ignore-errors (namestring (lisp-graphics/introspection:method-place method)))))
              (when (and path (or (search "/studio/" path) (search "/builder/" path)))
                (pushnew (cons (fdefinition each) method) found :key #'rest))))))))
  "The methods that Studio adds, some of them to functions of the engine.")
(defun make-program ()
  "Load the system described in this folder and save it as a program, without Studio where Miser can take it out."
  #+miser (loop for (function . method) in (shiftf *own-methods* nil) do (remove-method function method))
  (load "load.lisp"))

(defun studio-main ()
  (asdf:clear-configuration)
  (uiop:call-image-restore-hook)
  (handler-case
      (destructuring-bind (&optional task &rest more &aux (arguments (lisp-graphics/introspection:arguments))) (lisp-graphics/introspection:arguments)
        (setf *studio-dir* (merge-pathnames "LGE/" (user-homedir-pathname))
              studio::*own-command* (lambda (task &rest arguments) (list* (lisp-graphics/introspection:own-program) (title "--~(~A~)" task) arguments)))
        #+(and sbcl linux) (setf (symbol-value (uiop:find-symbol* :*shipped-client* :lisp-graphics/browser-scene)) (merge-pathnames "client/" (uiop:pathname-directory-pathname (lisp-graphics/introspection:own-program))))
        (cond ((equal task "--process") (studio::serve (let ((out (lisp-graphics/files:duplicate-descriptor 1))) (lisp-graphics/files:duplicate-descriptor 2 1) out)))
              ((equal task "--tools") (apply #'handoff:serve more))
              ((equal task "--check") (apply #'check:main more))
              ((equal task "--bake") (apply #'packaging:bake more))
              ((equal task "--program") (make-program))
              ((lisp-graphics/run/install:asked (make-instance 'lisp-graphics/run/install:installation :name "lge-studio" :title "LGE Studio" :category "Development;IDE") arguments))
              (t (open-libraries)
                 (lisp-graphics/run/report:call-with-reports (lambda () (run-studio arguments)) :application "lge-studio" :revision *built-from*))))
    (error (e) (format *error-output* "~&Studio failed: ~A~%" e) (lisp-graphics/introspection:quit 1))))

#+sbcl
(dolist (lib (copy-list sb-alien::*shared-objects*))
  (let ((name (file-namestring (sb-alien::shared-object-pathname lib))))
    (when (or (search "libcrypto" name) (search "libssl" name)) (sb-alien:unload-shared-object (sb-alien::shared-object-pathname lib)))))

#+miser
(let ((world (miser-exe:save-the-world (merge-pathnames "output/release/studio.mir" (uiop:getcwd)) :toplevel 'studio-main)))
  (uiop:delete-file-if-exists *target*)
  (packaging:attach (alexandria:read-file-into-byte-vector world) (cdr (second (packaging:load-kit))) *target*)
  (delete-file world))
#+(and sbcl linux)
(uiop:run-program (list "cp" "-R" (uiop:native-namestring (uiop:symbol-call :lisp-graphics/build/client :root)) (uiop:native-namestring (merge-pathnames "client" (uiop:pathname-directory-pathname (merge-pathnames *target*))))))
#+(and sbcl linux)
(uiop:symbol-call :lisp-graphics/deploy :save *target* #'studio-main)
#+(and sbcl darwin)
(apply #'sb-ext:save-lisp-and-die *target* :toplevel #'studio-main
       #+sb-core-compression :compression #+sb-core-compression t nil)
