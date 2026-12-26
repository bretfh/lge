;;; Build-time inputs for the saved Studio image. No compiler, source tree,
;;; Guix profile or installed Miser is consulted during a packaged export.
(in-package #:lisp-graphics/studio/native)
(host:define-alien-routine "memfd_create" host:int (name host:c-string) (flags host:unsigned-int))

(defun kit-bytes (file) (alexandria:read-file-into-byte-vector file))
(defun with-baker-file (bytes function)
  (let ((fd (memfd-create "lge-miser" 1)))
    (when (minusp fd) (error "Cannot create an in-memory Miser tool"))
    (with-open-stream (s (sys:make-fd-stream fd :output t :element-type '(unsigned-byte 8) :auto-close t))
      (write-sequence bytes s)
      (finish-output s)
      (funcall function (format nil "/proc/~D/fd/~D" (sb-posix:getpid) fd)))))

(load "native/miser/package.lisp")
(defparameter *runtimes* (lisp-graphics/packaging:runtimes *portable*))
(defparameter *baker-world* (kit-bytes "output/lisp-distribution/kit/canvas.mir"))

(defun deliver-snapshot (build stem)
  "Run the bundled Common Lisp compiler in a child with only the snapshot as input."
  (with-baker-file
   (cdar *runtimes*)
   (lambda (vm)
     (with-baker-file
      *baker-world*
      (lambda (world)
        (uiop:run-program (list vm world "image.lisp") :directory build
                          :output :interactive :error-output :interactive)))))
  (lisp-graphics/packaging:deliver (merge-pathnames "game.mir" build) *runtimes* stem))

(defun bake-application (destination name kind)
  (let* ((out (uiop:ensure-directory-pathname destination))
         (build (ensure-directories-exist (merge-pathnames "build/" out)))
         (stem (merge-pathnames (studio:export-name name) out)))
    (with-open-file (s (merge-pathnames "image.lisp" build) :direction :output :if-exists :error)
      (write-line "(in-package :cl-user)" s)
      (format s "(defparameter *name* ~S)~%" name)
      (cond ((equal kind "system")
             (destructuring-bind (&key file system entry directories revision)
                 (uiop:safe-read-file-form (merge-pathnames "system.sexp" out))
               (with-standard-io-syntax
                 (let ((*print-case* :downcase) (*print-readably* nil))
                   (format s "(asdf:initialize-source-registry '(:source-registry~{ (:directory ~S)~} :ignore-inherited-configuration))
(asdf:initialize-output-translations '(:output-translations (t ~S) :ignore-inherited-configuration))
(asdf:load-asd ~S)
(asdf:load-system ~S)
(defparameter *start* (uiop:ensure-function ~S :package :cl-user))
(defparameter *revision* ~S)~%"
                           directories (namestring (merge-pathnames "fasl/" (truename build))) file system entry (or revision ""))))))
            ((equal kind "scene")
             (format s "(defparameter *scene* (lisp-graphics/scene:project-factory
                         (lisp-graphics/scene:load-project \"../project.json\")))
(defun *start* () (lisp-graphics/app:run *scene* :backend :sdl :title ~S))
(defparameter *start* #'*start*)
(defparameter *revision* "")~%" name))
            (t (error "Unknown export type")))
      (write-line "(lisp-graphics/resource:pack)" s)
      (write-line "(defun run-briefly (factory options)
  (let ((lisp-graphics/app/runtime:*embed* nil))
    (apply #'lisp-graphics/app:run factory :frames 2 options)))
(defun start-application ()
  (cond ((member \"--self-test\" (miser-sys:program-arguments) :test #'equal)
      (let ((lisp-graphics/app/runtime:*embed* #'run-briefly))
        (funcall *start*)
        (write-line \"PASS standalone application\")))
     ((lisp-graphics/run/install:asked (make-instance 'lisp-graphics/run/install:installation :name *name* :icon (application-icon)) (miser-sys:program-arguments)))
     (t (lisp-graphics/run/report:call-with-reports *start* :application *name* :revision *revision*))))
(defun application-icon ()
  (let ((icon (find :icon (lisp-graphics/resource:resources) :key #'lisp-graphics/resource:name :test #'string-equal)))
    (when icon (let ((file (lisp-graphics/resource:file icon))) (when (string-equal \"png\" (pathname-type file)) file)))))
(miser-exe:save-the-world \"game.mir\" :toplevel 'start-application :exit t)" s))
    (deliver-snapshot build stem)))

(defun bake-canvas (project board destination name)
  "Build the trusted board snapshot using Studio's embedded Lisp environment."
  (let* ((out (uiop:ensure-directory-pathname destination))
         (build (ensure-directories-exist (merge-pathnames "build/" out)))
         (doc (checked-workshop (json:parse (uiop:read-file-string board))))
         (title (label-of (load-project project)))
         (stem (merge-pathnames (studio:export-name name) out)))
    (assert (plusp (length (canvas-list doc "scripts"))) () "Save game code before exporting")
    (with-open-file (s (merge-pathnames "image.lisp" build) :direction :output :if-exists :error
                       :external-format :utf-8)
      (let ((files (loop for song across (field doc "tracks") for i from 0
                         for pcm = (cue-audio song board) for file = (format nil "track-~D.pcm" i)
                         collect
                         (when pcm
                           (with-open-file (bytes (merge-pathnames file build) :direction :output
                                                 :element-type '(unsigned-byte 8) :if-exists :error)
                             (write-sequence pcm bytes))
                           file))))
        (format s "(lisp-graphics/studio/native::save-game ~S ~S '~S)~%" title (json:stringify doc) files)))
    (deliver-snapshot build stem)))
