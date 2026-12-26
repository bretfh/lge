(defpackage #:lisp-graphics/packaging
  (:use #:cl)
  (:local-nicknames (#:studio #:lisp-graphics/studio) (#:host #:sb-alien))
  (:export #:*lisp* #:*platforms* #:load-kit #:call-with-file #:bake #:playable-file)
  (:documentation "Turn a system into programs that need no Lisp. SBCL saves itself with the system in it. Miser saves an image that is attached to its small runtime."))
(in-package #:lisp-graphics/packaging)

(defvar *platforms* '("guix" "linux-x86_64"))
(defvar *kit* nil)
(defvar *lisp* :sbcl "The Lisp that programs are made with, :SBCL or :MISER.")

(defun engine-file (name) (asdf:system-relative-pathname :lisp-graphics name))
(defun load-kit ()
  "Build the runtimes and the image every program starts from, unless they are here, and read them."
  (or *kit*
      (flet ((bytes (name) (alexandria:read-file-into-byte-vector (engine-file (format nil "output/kit/~A" name)))))
        (uiop:run-program '("sh" "native/miser/kit") :directory (engine-file "") :output :interactive :error-output :interactive)
        (setf *kit* (cons (bytes "engine.mir") (loop for platform in *platforms* collect (cons platform (bytes (format nil "vm-~A" platform)))))))))

(host:define-alien-routine "memfd_create" host:int (name host:c-string) (flags host:unsigned-int))
(defun call-with-file (bytes function)
  "Call FUNCTION with the path of a file in memory that holds BYTES."
  (let ((fd (memfd-create "lge" 1)))
    (when (minusp fd) (error "Cannot create a file in memory"))
    (with-open-stream (out (sb-sys:make-fd-stream fd :output t :element-type '(unsigned-byte 8) :auto-close t))
      (write-sequence bytes out)
      (finish-output out)
      (funcall function (format nil "/proc/~D/fd/~D" (sb-posix:getpid) fd)))))

(defun attach (world runtime path)
  (with-open-file (out path :direction :output :element-type '(unsigned-byte 8) :if-exists :error)
    (write-sequence runtime out)
    (loop repeat (mod (- (length runtime)) 65536) do (write-byte 0 out))
    (write-sequence world out)
    (write-sequence (map 'vector #'char-code "MISERPRG") out)
    (dotimes (i 8) (write-byte (ldb (byte 8 (* i 8)) (length world)) out))
    (finish-output out)
    (sb-posix:fchmod (sb-sys:fd-stream-fd out) #o755))
  (format t "~&Built ~A~%" path))

(defparameter *program* (uiop:read-file-string (engine-file "native/program.lisp")))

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
(defgeneric save-program (lisp work folder name)
  (:documentation "Run load.lisp in WORK with LISP and leave the programs called NAME in FOLDER."))
(defmethod save-program ((lisp (eql :sbcl)) work folder name)
  (run-in work (studio:fresh-lisp (format nil "(load ~S)" (namestring (engine-file "native/engine.lisp"))) "(load \"load.lisp\")"))
  (rename-file (merge-pathnames "program" work) (merge-pathnames name folder)))
(defmethod save-program ((lisp (eql :miser)) work folder name)
  (let ((kit (load-kit)))
    (call-with-file (cdr (second kit)) (lambda (runtime) (call-with-file (first kit) (lambda (world) (run-in work (list runtime world "load.lisp"))))))
    (let ((world (alexandria:read-file-into-byte-vector (merge-pathnames "program.mir" work))))
      (loop for (platform . runtime) in (rest kit) do (attach world runtime (merge-pathnames (format nil "~A-~A" name platform) folder))))))

(defun bake (folder name &optional (lisp *lisp*))
  "Make the programs called NAME in FOLDER, where STUDIO:EXPORT has described the system."
  (let* ((folder (truename (uiop:ensure-directory-pathname folder))) (work (ensure-directories-exist (merge-pathnames "build/" folder))))
    (write-loader (merge-pathnames "load.lisp" work) name (uiop:safe-read-file-form (merge-pathnames "system.sexp" folder)) (namestring (merge-pathnames "fasl/" work)))
    (save-program (if (stringp lisp) (intern (string-upcase lisp) :keyword) lisp) work folder name)))

(defun playable-file (build)
  "The program made by BUILD that starts on this computer."
  (loop for ending in (list* "" (mapcar (lambda (platform) (format nil "-~A" platform)) *platforms*)) for file = (merge-pathnames (format nil "~A~A" (studio:build-name build) ending) (studio:build-folder build))
        when (uiop:file-exists-p file) return file))

(defclass program-build (studio:build) ((lisp :initform *lisp* :reader build-lisp)))
(defmethod studio:built-file ((build program-build)) (playable-file build))
(defmethod studio:build-class ((backend (eql :sdl))) 'program-build)
(defmethod studio:build-command ((build program-build))
  (studio:lisp-command :bake (namestring (studio:build-folder build)) (studio:build-name build) (string-downcase (build-lisp build))))
(defmethod studio:lisp-command ((task (eql :bake)) &rest arguments)
  (studio:fresh-lisp "(asdf:load-system :lisp-graphics/packaging)" (format nil "(lisp-graphics/packaging:bake~{ ~S~})" arguments) "(uiop:quit 0)"))
