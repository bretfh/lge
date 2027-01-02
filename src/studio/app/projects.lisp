(in-package #:lisp-graphics/studio/app)

(defvar *studio-dir* (asdf:system-relative-pathname :lisp-graphics "output/studio-native/"))
(defvar *recent* #())
(defvar *job* nil "The build that is running.")
(defvar *export* nil "The last build.")
(defvar *player* nil)
(defstruct export-details job system entry dependencies resources notices revision)
(defvar *export-details* nil)

(defun recent-file () (merge-pathnames ".lge-recent.cache" *studio-dir*))

(defun read-recent ()
  (or (ignore-errors
        (let ((v (json:parse (uiop:read-file-string (recent-file)))))
          (when (and (vectorp v) (not (stringp v)) (every #'stringp v))
            (subseq v 0 (min 8 (length v))))))
      #()))

(defun remember-project ()
  (let* ((path (namestring (let ((own (make-pathname :type "asd" :defaults *path*))) (if (uiop:file-exists-p own) own *path*))))
         (list (cons path (remove path (coerce (read-recent) 'list) :test #'equal))))
    (setf *recent* (coerce (subseq list 0 (min 8 (length list))) 'vector))
    (ignore-errors (objects:replace-file (ensure-directories-exist (recent-file)) (objects:octets (json:stringify *recent*))))))

(defun new-document (name)
  (flet ((child (id kind title &rest props)
           (object "id" id "parent" "root" "type" kind "name" title "props" (apply #'object props))))
    (let ((nodes (vector (object "id" "root" "type" "Group" "props" (object) "name" name)
                         (child "ground" "Floor" "Ground" "width" 12 "depth" 10 "colour" "#526a7a")
                         (child "player" "Player" "Player" "x" -2 "z" 2)
                         (child "light" "Light" "Key light" "x" 3 "y" 4 "z" 1)
                         (child "camera" "Camera" "Play camera" "y" 1 "yaw" 30 "span" 18))))
      (validate (object "version" 1 "name" name "entry" "main"
                        "scenes" (vector (object "name" name "id" "main" "nodes" nodes)))))))

(defun project-place (place)
  "The scene file or .asd that PLACE names, as a path, a folder or the name of a system."
  (if (equal "json" (pathname-type place)) (merge-pathnames place)
      (studio:project-file (studio:open-project place))))

(defun open-document (file)
  "Edit the scene in FILE, or the one beside an .asd. A project without one gets a starter scene that is only written when it is saved."
  (when (or (run-id *work*) (gesture *work*)) (error "Finish the current action first"))
  (let* ((path (make-pathname :type "json" :defaults file)) (text (lisp-graphics/studio/workspace:disk path)))
    (unless (or text (equal "asd" (pathname-type file))) (error "No scene at ~A" path))
    (let* ((next (start-work (if text (parse-project text) (new-document (pathname-name file))) (lisp-graphics/studio/workspace:disk-revision text)))
           (world (let ((*work* next)) (edit-world))))
      (setf *path* path *work* next)
      (install world)
      (remember-project)
      (note (title "Opened ~A" file)))))

(defun build-folder (name)
  (merge-pathnames (title "exports/~A-~36R/" name (random (ash 1 60) (make-random-state t))) *studio-dir*))

(defun export-revision (project)
  "Return the repository revision only when it contains the project definition."
  (let* ((directory (studio:project-directory project))
         (revision (written-revision directory)))
    (if (and revision
             (git:git directory (list "cat-file" "-e" (title "~A:./~A" revision (file-namestring (studio:project-file project)))) :missing t))
        revision "")))

(defun start-export (project system folder)
  (let* ((selected (studio:system project system))
         (name (studio:system-name selected))
         (revision (export-revision project))
         (details (make-export-details :system name :entry (studio:entry-point project selected)
                                       :revision revision :dependencies (studio:system-depends-on selected)
                                       :resources (mapcar #'studio:resource-name (studio:project-resources project))
                                       :notices (resource-notices project))))
    (setf (export-details-job details) (studio:export project folder :system name :revision revision))
    details))

(defun build-system (project system)
  (when *job* (error "Finish the current build first"))
  (let ((details (start-export project system (build-folder (substitute #\- #\/ system)))))
    (setf *job* (export-details-job details) *export* *job* *export-details* details))
  (note (title "Building ~A" (studio:build-name *job*))))

(defun built-program () (when (and *export* (not *job*) (eq :finished (provider:status *export*))) (packaging:playable-file *export*)))

(defun poll-build ()
  (when (and *player* (not (uiop:process-alive-p *player*)))
    (let ((code (uiop:wait-process (shiftf *player* nil))))
      (setf *refresh* t)
      (unless (zerop code) (setf *problem* (title "The program stopped with code ~D" code)))))
  (when (and *job* (not (eq :running (provider:status *job*))))
    (setf *job* nil *refresh* t)
    (if (built-program) (note (title "Built ~A" (built-program)))
        (setf *problem* (title "The build failed. See ~A" (studio:build-log *export*))))))

(defun play-export ()
  (when *player* (error "The program is running"))
  (setf *player* (uiop:launch-program (list (namestring (or (built-program) (error "Build the program first"))))
                                      :output :interactive :error-output :interactive)))
