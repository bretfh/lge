(lisp-graphics/resource:pack)
(lge-inventory:write-inventory (merge-pathnames "components.txt" (uiop:getcwd)))
(defun run-briefly (factory options)
  (let ((lisp-graphics/app/runtime:*embed* nil)) (apply #'lisp-graphics/app:run factory :frames 2 options)))
(defun application-icon ()
  (let* ((icon (find :icon (lisp-graphics/resource:resources) :key #'lisp-graphics/resource:name :test #'string-equal))
         (file (when icon (lisp-graphics/resource:file icon))))
    (when (and file (string-equal "png" (pathname-type file))) file)))
(defun start-application ()
  (let ((arguments #+miser (miser-sys:program-arguments) #-miser (rest sb-ext:*posix-argv*)))
    (cond ((member "--self-test" arguments :test #'equal)
           (let ((lisp-graphics/app/runtime:*embed* #'run-briefly))
             (funcall *start*)
             (format t "PASS standalone application (~A)~%" (lisp-implementation-type))))
          ((lisp-graphics/run/install:asked
            (make-instance 'lisp-graphics/run/install:installation :name *name* :icon (application-icon)) arguments))
          (t (lisp-graphics/run/report:call-with-reports *start* :application *name* :revision *revision*)))))
(defparameter *program* (ensure-directories-exist (merge-pathnames (format nil "program/~A" *name*) (uiop:getcwd))))
;; A program finds its C libraries where they were when it was built, or else where the system keeps them.
(when (uiop:getenvp "LD_LIBRARY_PATH")
  (setf cffi:*foreign-library-directories*
        (append cffi:*foreign-library-directories* (remove nil (uiop:getenv-absolute-directories "LD_LIBRARY_PATH")))))
#+miser
(defparameter *literals*
  (let ((held nil))
    (flet ((hold (function)
             (when (typep function 'generic-function)
               (dolist (method (miser-mop:generic-function-methods function))
                 (dolist (each (miser-mop:method-specializers method))
                   (when (typep each 'miser-mop:eql-specializer) (pushnew each held)))))))
      (do-all-symbols (name held)
        (dolist (each (list name `(setf ,name))) (when (fboundp each) (hold (fdefinition each)))))))
  "Stripping drops every method on a symbol whose specializer nothing holds, though calls still reach it.")
#+miser
(miser-exe:save-executable *program* :toplevel (lambda () (setf *literals* nil) (start-application)) :level 3)
#+sbcl
(when (find-package :lisp-graphics/deploy) (uiop:symbol-call :lisp-graphics/deploy :save *program* #'start-application :title *name*))
#-miser
(let ((folders cffi:*foreign-library-directories*))
  (dolist (library sb-alien::*shared-objects*)
    (let* ((name (sb-alien::shared-object-namestring library))
           (file (unless (find #\/ name) (some (lambda (folder) (uiop:file-exists-p (merge-pathnames name folder))) folders))))
      (when file (setf (sb-alien::shared-object-namestring library) (uiop:native-namestring (truename file))))))
  (sb-ext:save-lisp-and-die *program* :executable t :save-runtime-options t
    :toplevel (lambda () (asdf:clear-configuration) (uiop:call-image-restore-hook) (start-application) (finish-output) (sb-ext:exit))))
