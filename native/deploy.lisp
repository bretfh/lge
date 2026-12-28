(defpackage #:lisp-graphics/deploy
  (:use #:cl)
  (:export #:save #:own-libraries)
  (:documentation "Save the running Lisp as a program, with the C libraries it opens in lib/ beside it."))
(in-package #:lisp-graphics/deploy)

(setf deploy:*library-location* #p"lib/")

(defparameter *opened* '(lisp-graphics/sdl::sdl3 lisp-graphics/window/cairo::cairo lisp-graphics/window/cairo::pango))
(defparameter *left* '("ld-linux" "libc" "libm" "libdl" "libpthread" "librt" "libresolv" "libgcc_s" "libstdc++")
  "Libraries every Linux has, which must be its own because its graphics driver uses them too.")

(defun own-libraries ()
  "The folder of libraries beside the running program, or NIL when it was started from source."
  (when (deploy:deployed-p) (uiop:directory-exists-p (deploy:library-directory))))
(defun left-p (name)
  (some (lambda (each) (and (uiop:string-prefix-p each name) (find (char name (length each)) ".-"))) *left*))
(defun needed (path)
  "Every library that the one at PATH needs, as absolute paths."
  (loop for line in (uiop:run-program (list "ldd" (uiop:native-namestring path)) :output :lines)
        for arrow = (search "=> /" line) for end = (and arrow (position #\Space line :start (+ arrow 3)))
        for file = (and arrow (pathname (subseq line (+ arrow 3) end)))
        do (when (search "not found" line) (error "~A needs ~A" path (string-trim '(#\Tab #\Space) line)))
        when (and file (not (left-p (file-namestring file)))) collect file))
(defun source-of (name)
  (let ((file (cffi::foreign-library-pathname (cffi::get-foreign-library name))))
    (or (loop for folder in (append (uiop:ensure-list (own-libraries)) (uiop:getenv-absolute-directories "LGE_LIBRARIES") deploy:*system-source-directories*)
              for found = (first (directory (merge-pathnames (file-namestring file) folder))) when found return found)
        (error "Cannot find ~A" file))))

(deploy:define-hook (:cold-boot own-path) ()
  "The name a program is started by can be a link to it or a word found in PATH."
  (setf (first sb-ext:*posix-argv*) (uiop:native-namestring sb-ext:*runtime-pathname*)))
(deploy:define-hook (:cold-boot say-errors) ()
  "Deploy leaves without a word when a program fails to start, unless it is asked to debug."
  (setf (uiop:getenv "DEPLOY_DEBUG_BOOT") "1")
  (sb-ext:disable-debugger))
(deploy:define-hook (:deploy needed-libraries 100) (directory)
  (let ((folder (ensure-directories-exist (merge-pathnames deploy:*library-location* directory))) (own (own-libraries)))
    (dolist (file (if own (uiop:directory-files own)
                      (remove-duplicates (loop for name in *opened* append (needed (deploy:library-path (deploy:ensure-library name)))) :key #'file-namestring :test #'equal)))
      (uiop:copy-file file (merge-pathnames (file-namestring file) folder)))))
(deploy:define-hook (:deploy relative-libraries -100) (directory)
  (unless (own-libraries)
    (dolist (file (uiop:directory-files (merge-pathnames deploy:*library-location* directory)))
      (uiop:run-program (list "patchelf" "--force-rpath" "--set-rpath" "$ORIGIN" (uiop:native-namestring file)) :error-output :output :output :string))))

(defun save (path main)
  "End this Lisp and leave at PATH a program that calls MAIN."
  (dolist (name *opened*) (unless (cffi:foreign-library-loaded-p name) (cffi:load-foreign-library name)))
  (dolist (library (deploy:list-libraries))
    (let ((mine (member (deploy:library-name library) *opened*)))
      (setf (deploy:library-dont-deploy-p library) (not mine) (deploy:library-dont-open-p library) (not mine))
      (when mine (setf (deploy:library-path library) (source-of (deploy:library-name library))))))
  (setf deploy::*compression-factor* nil)
  (pushnew :deploy-console *features*)
  (deploy:deploy 'deploy:deploy-op :output-file (merge-pathnames path) :entry-point main))
