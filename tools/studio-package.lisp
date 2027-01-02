;;; Make Studio a program at the path given, with its libraries and the browser client.
(require :asdf)
(asdf:load-system :lisp-graphics/studio)
(asdf:load-system :lisp-graphics/studio-pipeline)
(dolist (name '(:lisp-graphics/deploy :lisp-graphics/app-browser)) (asdf:load-system name))
(uiop:symbol-call :lisp-graphics/browser-scene :ensure-client)
(in-package #:lisp-graphics/studio/app)

(defvar *target* (merge-pathnames (first (uiop:command-line-arguments)) (uiop:getcwd)))
(cache-shaders #+darwin t #-darwin nil)
#+sbcl (lisp-graphics/window:prepare-image)
(defparameter *built-from* (or (ignore-errors (uiop:run-program '("git" "rev-parse" "HEAD") :output '(:string :stripped t))) ""))

(loop for (nil . template) in (studio:templates) do
  (dolist (name (studio:template-uses template)) (unless (search "browser" (string-downcase name)) (asdf:load-system name))))
(load (asdf:system-relative-pathname :lisp-graphics "tools/inventory.lisp"))
(lge-inventory:write-inventory (merge-pathnames "components.txt" *target*))
(dolist (name (asdf:already-loaded-systems)) (asdf:register-immutable-system name))

(defun studio-main ()
  (asdf:clear-configuration)
  (uiop:call-image-restore-hook)
  (handler-case
      (destructuring-bind (&optional task &rest more &aux (arguments (lisp-graphics/introspection:arguments))) (lisp-graphics/introspection:arguments)
        (setf *studio-dir* (merge-pathnames "LGE/" (user-homedir-pathname))
              studio::*own-command* (lambda (task &rest arguments) (list* (lisp-graphics/introspection:own-program) #+darwin "--noinform" (title "--~(~A~)" task) arguments)))
        (setf lisp-graphics/browser-scene::*shipped-client* (lisp-graphics/deploy:beside "client"))
        (cond ((equal task "--process") (studio::serve (let ((out (lisp-graphics/files:duplicate-descriptor 1))) (lisp-graphics/files:duplicate-descriptor 2 1) out)))
              ((equal task "--tools") (apply #'handoff:serve more))
              ((equal task "--check") (apply #'check:main more))
              ((equal task "--bake") (apply #'packaging:bake more))
              ((equal task "--program") (load "load.lisp"))
              ((lisp-graphics/run/install:asked (make-instance 'lisp-graphics/run/install:installation :name "lge-studio" :title "LGE Studio" :category "Development;IDE") arguments))
              (t (lisp-graphics/run/report:call-with-reports (lambda () (run-studio arguments)) :application "lge-studio" :revision *built-from*))))
    (error (e) (format *error-output* "~&Studio failed: ~A~%" e) (lisp-graphics/introspection:quit 1))))

(dolist (lib (copy-list sb-alien::*shared-objects*))
  (let ((name (file-namestring (sb-alien::shared-object-pathname lib))))
    (when (or (search "libcrypto" name) (search "libssl" name)) (sb-alien:unload-shared-object (sb-alien::shared-object-pathname lib)))))

(let ((client #+darwin (merge-pathnames (title "~A.app/Contents/Resources/client" (file-namestring *target*)) *target*) #-darwin (merge-pathnames "client" *target*)))
  (ensure-directories-exist client)
  (uiop:run-program (list "cp" "-R" (string-right-trim "/" (uiop:native-namestring (uiop:symbol-call :lisp-graphics/build/client :root))) (uiop:native-namestring client))))
(lisp-graphics/deploy:save *target* #'studio-main :title "LGE Studio")
