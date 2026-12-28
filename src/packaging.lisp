(defpackage #:lisp-graphics/packaging
  (:use #:cl)
  (:local-nicknames (#:studio #:lisp-graphics/studio))
  (:export #:*lisp* #:bake #:program-in #:seal #:playable-file)
  (:documentation "Turn a system into programs that need no Lisp. The Lisp that builds one saves itself with the system in it."))
(in-package #:lisp-graphics/packaging)

(defvar *lisp* #+miser :miser #-miser :sbcl "The Lisp that programs are made with, :SBCL or :MISER.")

(defun engine-file (name) (asdf:system-relative-pathname :lisp-graphics name))
(defparameter *program* (uiop:read-file-string (engine-file "tools/program.lisp")))

(defun write-loader (path name record cache)
  "Write the Lisp that loads the system in RECORD and saves it as a program."
  (destructuring-bind (&key file system entry directories revision) record
    (with-open-file (out path :direction :output :if-exists :error :external-format :utf-8)
      (with-standard-io-syntax
        (let ((*print-readably* nil) (*package* (find-package :cl-user)))
          (dolist (form `((in-package :cl-user)
                          (asdf:initialize-source-registry
                           '(:source-registry ,@(loop for directory in directories collect (list :directory directory)) :ignore-inherited-configuration))
                          (asdf:initialize-output-translations '(:output-translations (t ,cache) :ignore-inherited-configuration))
                          (asdf:load-asd ,file)
                          (asdf:load-system ,system)
                          (defparameter cl-user::*name* ,name)
                          (defparameter cl-user::*start* (uiop:ensure-function ,entry :package :cl-user))
                          (defparameter cl-user::*revision* ,(or revision ""))))
            (print form out))
          (terpri out)
          (write-string *program* out))))))

(defun run-in (folder command) (uiop:run-program command :directory folder :output :interactive :error-output :interactive))
(defgeneric program-command (lisp)
  (:documentation "The program and arguments that build load.lisp, in the current folder, with LISP.")
  (:method ((lisp (eql :sbcl))) (studio:lisp-command :program))
  (:method ((lisp (eql :miser)))
    (flet ((name (file) (uiop:native-namestring (engine-file file))))
      (list "env" "LGE_LISP=miser" (name "lge") "lisp" "-l" (name "tools/engine.lisp") "load.lisp"))))

(defun program-in (folder name)
  "The program called NAME in FOLDER, which on macOS can be inside an application, or NIL."
  (loop for form in '("~A" "~A.app/Contents/MacOS/~:*~A") for file = (uiop:file-exists-p (merge-pathnames (format nil form name) folder)) when file return file))
(defun seal (folder)
  "Sign the applications in FOLDER, unless this is not macOS. Without a signature it does not start them."
  (dolist (each (uiop:subdirectories folder))
    (when (uiop:string-suffix-p (first (last (pathname-directory each))) ".app")
      (uiop:run-program (list "codesign" "--force" "--sign" "-" (string-right-trim "/" (uiop:native-namestring each))) :error-output :interactive))))

(defun save-program (lisp work folder name)
  "Build the program in WORK and put it in FOLDER as NAME, with its libraries when it has its own."
  (let ((made (ensure-directories-exist (merge-pathnames "program/" work))))
    (run-in work (program-command lisp))
    (seal made)
    (uiop:run-program (list "sh" "-c" "mv \"$1\"* \"$2\"" "sh" (uiop:native-namestring made) (uiop:native-namestring folder)) :error-output :interactive))
  (or (program-in folder name) (error "~A did not save" name)))

(defun bake (folder name &optional (lisp *lisp*))
  "Make the program called NAME in FOLDER, where STUDIO:EXPORT has described the system."
  (let* ((folder (truename (uiop:ensure-directory-pathname folder))) (work (ensure-directories-exist (merge-pathnames "build/" folder))))
    (write-loader (merge-pathnames "load.lisp" work) name (uiop:safe-read-file-form (merge-pathnames "system.sexp" folder)) (namestring (merge-pathnames "fasl/" work)))
    (save-program (if (stringp lisp) (intern (string-upcase lisp) :keyword) lisp) work folder name)))

(defun playable-file (build)
  "The program made by BUILD, once there is one."
  (program-in (studio:build-folder build) (studio:build-name build)))

(defclass program-build (studio:build) ((lisp :initform *lisp* :reader build-lisp)))
(defmethod studio:built-file ((build program-build)) (playable-file build))
(defmethod studio:build-class ((backend (eql :sdl))) 'program-build)
(defmethod studio:build-command ((build program-build))
  (studio:lisp-command :bake (namestring (studio:build-folder build)) (studio:build-name build) (string-downcase (build-lisp build))))
(defmethod studio:lisp-command ((task (eql :program)) &rest arguments)
  (declare (ignore arguments))
  (studio:fresh-lisp (format nil "(load ~S)" (namestring (engine-file "tools/engine.lisp"))) "(load \"load.lisp\")"))
(defmethod studio:lisp-command ((task (eql :bake)) &rest arguments)
  (studio:fresh-lisp "(asdf:load-system :lisp-graphics/packaging)" (format nil "(lisp-graphics/packaging:bake~{ ~S~})" arguments) "(uiop:quit 0)"))
