(in-package #:lisp-graphics/studio/native)

(unless (fboundp 'production-data)
  (load "native/studio/canvas-data.lisp")
  (load "native/studio/board.lisp"))

(defun canvas-builder (dir name)
  (when *bundled-canvas*
    (return-from canvas-builder
      (list (namestring sb-ext:*runtime-pathname*) "--bake-canvas" (namestring dir) name)))
  (unless (and *engine-root* (probe-file (merge-pathnames "native/studio/bake" *engine-root*)))
    (error "Set the engine directory for the native Canvas builder"))
  (list (namestring (merge-pathnames "native/studio/bake" *engine-root*))
        (namestring (merge-pathnames "project.json" dir))
        (namestring (merge-pathnames "workshop.json" dir)) (namestring dir) name))

(defun play-production (test-scene)
  (when *player* (error "Close the previous preview first"))
  (setf *player* (funcall (production-hook :play) (document *work*)
                          (when test-scene (scene-id *work*)) (production-data)))
  (note "Launched project preview"))

(defun application-builder (dir name kind)
  (if *bundled-canvas*
      (list (namestring sb-ext:*runtime-pathname*) "--bake-application" (namestring dir) name kind)
      (append (canvas-builder dir name) (list kind))))

(defun scene-builder (dir name)
  (application-builder dir name "scene"))

(defun build-production (text &optional (builder (production-hook :build)))
  (when (or *job* (run-id *work*)) (error "Finish the current build or play session"))
  (when (dirty-p) (error "Save changes before exporting"))
  (let* ((name (export-name text))
         (project (lisp-graphics/studio/workspace:disk *path*)) (data (production-data)))
    (unless (and project (equal (revision *work*) (lisp-graphics/studio/workspace:disk-revision project))
                 (equal *workshop-revision* (lisp-graphics/studio/workspace:disk-revision (lisp-graphics/studio/workspace:disk *workshop-path*))))
      (error "Project or workshop changed externally. Reload first."))
    (let ((dir (export-directory name)))
      (publish-new (merge-pathnames "project.json" dir) project)
      (publish-new (merge-pathnames "workshop.json" dir) (json:stringify data :pretty t))
      (when (eq builder #'canvas-builder)
        (copy-cue-audio data *workshop-path* (merge-pathnames "workshop.json" dir)))
      (launch-build name dir (funcall builder dir name)
                    (or (eq builder #'canvas-builder) (eq builder #'scene-builder))))))

(defun launch-build (name dir cmd portable)
  (let ((log (merge-pathnames "build.log" dir)))
    (assert (and (consp cmd) (every #'stringp cmd)) () "Build adapter must return an argument list")
    (setf *export* (object "state" "Failed" "project" (label-of (document *work*)) "game" name
                           "folder" (namestring dir) "log" (namestring log) "revision" (revision *work*)
                           "portable" (and *portable* portable))
          *job* (uiop:launch-program cmd :directory (uiop:pathname-directory-pathname *path*)
                                         :output log :if-output-exists :error :error-output :output)
          (gethash "state" *export*) "Building")
    (note (title "Building ~A" name))))

(defun export-directory (name)
  (let ((dir (merge-pathnames (title "exports/~A-~36R-~36R/" name (get-universal-time)
                                     (random (ash 1 40) (make-random-state t)))
                              (merge-pathnames *studio-dir*))))
    (when (probe-file dir) (error "Export destination exists"))
    (ensure-directories-exist dir)))

(defun build-system (project system-name)
  (when *job* (error "Finish the current build first"))
  (unless (or *bundled-canvas* *engine-root*) (error "Set the engine directory for the native builder"))
  (let* ((system (studio:system project system-name)) (name (export-name (substitute #\- #\/ system-name)))
         (package (let ((window (first (studio:windows project)))) (and window (studio:window-package window))))
         (entry (cond ((studio:system-entry-point system))
                      ((and package (uiop:string-prefix-p "lge-project-" package)) (title "~A:run" package))
                      (t (error "~A has no entry point. Enter the function that starts it first." system-name))))
         (dir (export-directory name)))
    (publish-new (merge-pathnames "system.sexp" dir)
                 (with-standard-io-syntax (setf *print-readably* nil)
                   (prin1-to-string (list :file (namestring (studio:project-file project)) :system system-name :entry entry
                                          :revision (or (written-revision) "") :directories (mapcar #'namestring (studio:dependency-directories project system-name))))))
    (launch-build name dir
                  (if *bundled-canvas*
                      (list (namestring sb-ext:*runtime-pathname*) "--bake-application" (namestring dir) name "system")
                      (list (namestring (merge-pathnames "native/studio/bake" *engine-root*)) (namestring dir) name "system"))
                  t)))
