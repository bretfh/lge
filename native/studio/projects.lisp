(in-package #:lge2/studio/native)

(defvar *engine-root* (truename "./"))
(defvar *studio-dir* (merge-pathnames "output/studio-native/"))
(defvar *example* (uiop:read-file-string "examples/courtyard/project.json"))
(defvar *recent* #())
(defvar *project-sequence* 0)
(defvar *job* nil)
(defvar *portable* nil)
(defvar *workshop-path* nil)
(defvar *bundled-canvas* nil)
(defvar *player* nil)
(defvar *export* nil)
(defvar *rig-file* nil)

(defun project-file (text)
  (let ((path (merge-pathnames (uiop:parse-native-namestring text))))
    (unless (and (pathname-name path) (string-equal "json" (pathname-type path))
                 (not (wild-pathname-p path)))
      (error "Choose a project filename ending in .json"))
    (when (uiop:string-suffix-p (string-downcase (pathname-name path)) ".workshop")
      (error "Choose a project, not a Workshop sidecar"))
    path))

(defun default-workshop (path)
  (make-pathname :name (concatenate 'string (pathname-name path) ".workshop") :type "json" :defaults path))

(defun history-file (sidecar)
  (make-pathname :name (concatenate 'string "." (pathname-name sidecar)) :type "recovery" :defaults sidecar))

(defun file-entry (path)
  ;; PROBE-FILE misses dangling symlinks. They still own the destination.
  (handler-case (sb-posix:lstat (namestring path))
    (sb-posix:syscall-error (e)
      (unless (= sb-posix:enoent (sb-posix:syscall-errno e)) (error e)))))

(defun publish-new (path text)
  ;; Hard-link the flushed sibling into an unclaimed name. A racing writer
  ;; wins or loses atomically, never overwrites an existing file.
  (uiop:with-temporary-file (:stream out :pathname tmp :external-format :utf-8
                              :directory (uiop:pathname-directory-pathname path))
    (write-string text out)
    (finish-output out)
    (sb-posix:fsync (sb-sys:fd-stream-fd out))
    (let ((identity (sb-posix:fstat (sb-sys:fd-stream-fd out))))
      (sb-posix:link (namestring tmp) (namestring path))
      identity)))

(defun create-project-pair (path doc copy)
  (let* ((text (format nil "~A~%" (json:stringify (validate doc) :pretty t)))
         (side (default-workshop path))
         (dir (uiop:pathname-directory-pathname (ensure-directories-exist path)))
         (source (when copy (fresh-workshop-text))))
    (lge2/studio/objects:locked
     dir (lambda ()
           (when (or (file-entry path) (file-entry side) (file-entry (history-file side)))
             (error "Project, Workshop or recovery file already exists. Choose a different name."))
           (let ((ours nil) (done nil))
             (unwind-protect
                  (progn
                    (when source
                      (copy-cue-audio (production-data) *workshop-path* side)
                      (setf ours (publish-new side source)))
                    (when copy (fresh-workshop-text))
                    (publish-new path text)
                    (setf done t))
               ;; Roll back only our incomplete pair, never a replacement.
               (when (and ours (not done))
                 (let ((now (file-entry side)))
                   (when (and now (= (sb-posix:stat-ino now) (sb-posix:stat-ino ours))
                              (= (sb-posix:stat-dev now) (sb-posix:stat-dev ours)))
                     (sb-posix:unlink (namestring side)))))))))
    (lge2/studio::disk-revision text)))

(defun recent-file () (merge-pathnames ".lge-recent.cache" *studio-dir*))

(defun read-recent ()
  (or (ignore-errors
        (let ((v (json:parse (uiop:read-file-string (recent-file)))))
          (when (and (vectorp v) (not (stringp v)) (every #'stringp v))
            (subseq v 0 (min 8 (length v))))))
      #()))

(defun remember-project ()
  (let* ((path (namestring *path*))
         (list (cons path (remove path (coerce (read-recent) 'list) :test #'equal))))
    (setf *recent* (coerce (subseq list 0 (min 8 (length list))) 'vector))
    ;; Recent files are a convenience. A cache failure cannot invalidate a save.
    (ignore-errors
      (let ((path (ensure-directories-exist (recent-file))))
        (uiop:with-temporary-file (:stream out :pathname tmp :external-format :utf-8
                                   :directory (uiop:pathname-directory-pathname path))
          (write-string (json:stringify *recent*) out)
          (finish-output out)
          (uiop:rename-file-overwriting-target tmp path))))))

(defun new-document (name)
  (when (zerop (length (string-trim " " name))) (error "Enter a project name"))
  (validate (object "version" 1 "name" name "entry" "main"
                    "scenes" (vector (object "name" name "id" "main"
                                      "nodes" (vector (object "id" "root" "type" "Group" "props" (object) "name" name)))))))

(defun project-command (request)
  (when (or (run-id *work*) (gesture *work*)) (error "Finish the current action first"))
  (let* ((op (field request "op")) (path (project-file (field request "value")))
         (copy (equal op "save-as")) (open (equal op "load-project")))
    (when (and (not copy) (dirty-p) (not (equal "yes" (field request "discard"))))
      (error "Save the current draft or confirm discarding it"))
    (cond (open (unless (uiop:file-exists-p path) (error "No project at ~A" path)))
          ((probe-file path) (error "File exists. Choose a new name or open the file.")))
    (let* ((text (when open (or (lge2/studio::disk path) (error "Project unavailable"))))
           (doc (cond (open (parse-project text)) (copy (document *work*))
                      (t (new-document (field request "name")))))
           (next (if copy *work* (start-work doc (lge2/studio::disk-revision text))))
           (world (unless copy (let ((*work* next)) (edit-world)))))
      ;; Validate and instantiate before replacing the current workspace.
      (unless open
        (let ((saved-text (json:stringify doc)))
          (setf (revision next) (create-project-pair path doc copy) (saved next) saved-text)))
      (setf *path* path *work* next)
      (unless copy (install world))
      (incf *project-sequence*)
      (remember-project)
      (note (format nil "~A ~A" (if open "Opened" "Saved") path)))))

(defun export-name (text)
  (let ((name (string-downcase text)))
    (unless (and (<= 1 (length name) 48) (char<= #\a (char name 0) #\z)
                 (every (lambda (c) (or (char<= #\a c #\z) (char<= #\0 c #\9) (find c "-_"))) name))
      (error "Start with a letter and use up to 48 letters, digits, hyphens or underscores"))
    name))

(defun export-ready-p ()
  (and *engine-root* (probe-file (merge-pathnames "native/offline/package" *engine-root*))))

(defun configure-engine (directory)
  (let ((root (truename (uiop:ensure-directory-pathname (uiop:parse-native-namestring directory)))))
    (unless (and (uiop:file-exists-p (merge-pathnames "native/offline/package" root))
                 (uiop:file-exists-p (merge-pathnames "Makefile" root)))
      (error "Choose the root directory of a trusted LGE checkout"))
    (setf *engine-root* root)
    (note (format nil "Using build tools in ~A" root))))

(defun begin-export (text)
  (unless (export-ready-p) (error "Set LGE_ENGINE to a trusted LGE checkout for Miser builds"))
  (when (or *job* (run-id *work*)) (error "A build or play session is active"))
  (when (dirty-p) (error "Save changes before exporting"))
  (let* ((game (concatenate 'string "studio-" (export-name text)))
         (saved (lge2/studio::disk *path*))
         (dir (format nil "output/studio-native/exports/~A-~36R-~36R/"
                      game (get-universal-time) (random (ash 1 40) (make-random-state t))))
         (out (merge-pathnames dir *engine-root*))
         (log (merge-pathnames "build.log" out)))
    (unless (and saved (equal (revision *work*) (lge2/studio::disk-revision saved)))
      (error "Project changed on disk. Reopen it or use Save As."))
    (when (probe-file out) (error "Export folder already exists"))
    (with-open-file (s (ensure-directories-exist (merge-pathnames "project.json" out))
                       :direction :output :if-exists :error :external-format :utf-8)
      (write-string saved s))
    (setf *export* (object "state" "Failed" "folder" (namestring out) "log" (namestring log)
                           "project" (label-of (document *work*))
                           "game" game "revision" (revision *work*))
          *job* (uiop:launch-program
                 (append (list "flock" "output/studio-native/export.lock" "make" "miser-package"
                               (concatenate 'string "GAME=" game)
                               (concatenate 'string "PROJECT:=" dir "project.json")
                               (concatenate 'string "LGE_DIST:=" dir))
                         (when *rig-file*
                           (list (lge2/build/miser::make-path-argument "LGE_RIG" *rig-file*))))
                 :directory *engine-root* :output log :if-output-exists :error :error-output :output))
    (setf (gethash "state" *export*) "Building")
    (note (format nil "Building ~A in the background" game))))

(defun export-path (suffix)
  (concatenate 'string (field *export* "folder") (field *export* "game") suffix))

(defun poll-build ()
  (when (and *player* (not (uiop:process-alive-p *player*)))
    (let ((code (uiop:wait-process *player*)))
      (setf *player* nil *refresh* t)
      (unless (zerop code) (setf *problem* (format nil "Player exited with code ~D" code)))))
  (when (and *job* (not (uiop:process-alive-p *job*)))
    (let ((ok (and (zerop (uiop:wait-process *job*)) (or (field *export* "portable") (probe-file (export-path "-guix")))
                   (probe-file (export-path "-linux-x86_64")))))
      (setf *job* nil *refresh* t (gethash "state" *export*) (if ok "Ready" "Failed"))
      (if ok (note (format nil "Built ~A" (export-path "-linux-x86_64")))
          (setf *problem* (format nil "Build failed. See ~A" (field *export* "log")))))))

(defun play-export ()
  (unless (and *export* (equal "Ready" (field *export* "state")) (not *player*))
    (error "No finished build available or a player is running"))
  (setf *player* (uiop:launch-program (list (export-path (if (field *export* "portable") "-linux-x86_64" "-guix")))
                                      :output :interactive :error-output :interactive)))
