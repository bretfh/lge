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
  "Package a trusted interface or a self-contained scene with the SDL runtime."
  (let* ((out (uiop:ensure-directory-pathname destination))
         (build (ensure-directories-exist (merge-pathnames "build/" out)))
         (stem (merge-pathnames (export-name name) out)))
    (with-open-file (s (merge-pathnames "image.lisp" build) :direction :output :if-exists :error)
      (write-line "(in-package :cl-user)" s)
      (cond ((equal kind "interface")
             (format s "(load ~S)~%(load ~S)~%" "../actions.lisp" "../view.lisp")
             (format s "(defparameter *factory* #'lge-project-~A:make-application)~%" (export-name name)))
            ((equal kind "scene")
             (write-line "(defparameter *factory* (lisp-graphics/scene:project-factory
                            (lisp-graphics/scene:load-project \"../project.json\")))" s))
            (t (error "Unknown export type")))
      (format s "(defun start-application ()
  (let ((check (member \"--self-test\" (miser-sys:program-arguments) :test #'equal)))
    (lisp-graphics/app:run *factory* :backend :sdl :title ~S :frames (when check 2))
    (when check (write-line \"PASS standalone SDL application\"))))
(miser-exe:save-the-world \"game.mir\" :toplevel 'start-application :exit t)~%" name))
    (deliver-snapshot build stem)))

(defun bake-canvas (project board destination name)
  "Build the trusted board snapshot using Studio's embedded Lisp environment."
  (let* ((out (uiop:ensure-directory-pathname destination))
         (build (ensure-directories-exist (merge-pathnames "build/" out)))
         (doc (checked-workshop (json:parse (uiop:read-file-string board))))
         (title (label-of (load-project project)))
         (stem (merge-pathnames (export-name name) out)))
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
