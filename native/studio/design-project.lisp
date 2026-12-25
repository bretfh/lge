(in-package #:lisp-graphics/studio/native)

(defstruct design-session
  path name directory document legacy source actions
  (selected "start") (layer 0) (tool :move) (size 5) (color #xffd597)
  tree inspected (mode :layout) (state :normal) (scope :id)
  (left 228) (right 284) (bottom 126) gesture scratch spans
  past future instance (tab :interface) (file :view) jump
  proposal proposal-base (output "") (zoom 1))

(defun design-path (session file)
  (merge-pathnames file (design-session-directory session)))

(defun design-disk (session file)
  (let ((path (design-path session file)))
    (when (probe-file path) (uiop:read-file-string path :external-format :utf-8))))

(defun design-slug (s)
  (let ((slug (string-trim "-" (map 'string (lambda (c)
                                                (cond ((or (char<= #\a c #\z) (digit-char-p c)) c)
                                                      (t #\-))) (string-downcase s)))))
    (when (or (zerop (length slug)) (> (length slug) 44))
      (error "Use a project name of 1 to 44 letters or digits"))
    (if (digit-char-p (char slug 0)) (title "app-~A" slug) slug)))

(defun reset-design-caches (session)
  (setf (design-session-tree session) nil (design-session-inspected session) nil
        (design-session-spans session) nil (design-session-gesture session) nil
        (design-session-scratch session) nil)
  (let* ((doc (design-session-document session)) (layers (getf doc :layers)))
    (setf (design-session-layer session) (max 0 (min (1- (length layers)) (design-session-layer session))))
    (unless (ignore-errors (b:find-control doc (design-session-selected session)))
      (setf (design-session-selected session) (getf (getf doc :root) :id)))))

(defun open-design (path &optional (template :application))
  "Read design data only. Application source is loaded on explicit trusted Run."
  (let* ((dir (design-directory path))
         (system (when (probe-file dir) (design-system dir)))
         (session (make-design-session :path path :directory dir
                                       :name (if system (export-name (pathname-name system))
                                                 (design-slug (pathname-name path)))))
         (source (design-disk session "view.lisp"))
         (title (label-of (document *work*)))
         (layout (design-disk session ".layout"))
         (legacy (and source (uiop:string-prefix-p ";; Rendered from design.sexp" source)
                      (design-disk session "design.sexp"))))
    (setf (design-session-legacy session) legacy
          (design-session-source session) source
          (design-session-actions session) (design-disk session "actions.lisp")
          (design-session-document session)
          (cond (legacy
                 (unless (equal (design-disk session ".view-revision") (objects:content-id source))
                   (error "Legacy view.lisp changed on disk. Check the project before migrating."))
                 (b:read-design legacy))
                (source (b:read-view source (design-session-name session) title))
                ((design-disk session "design.sexp") (error "Missing legacy view.lisp"))
                (t (b:new-design :name title :template template))))
    (when layout
      (ignore-errors
        (destructuring-bind (l r h) (mapcar #'parse-integer (uiop:split-string layout))
          (when (and (<= 160 l 450) (<= 190 r 450) (<= 72 h 400))
            (setf (design-session-left session) l (design-session-right session) r
                  (design-session-bottom session) h)))))
    (reset-design-caches session)
    session))

(defun designer (desk)
  (let ((session (desk-designer desk)))
    (if (and session (equal *path* (design-session-path session))) session
        (setf (desk-designer desk) (open-design *path*)))))

(defun design-revision (session)
  (objects:content-id (vector (or (design-session-source session) "")
                              (or (design-session-actions session) ""))))

(defun check-design-head (session)
  (when (and (design-session-legacy session)
             (not (equal (design-session-legacy session) (design-disk session "design.sexp"))))
    (error "Legacy project changed. Reload before editing."))
  (loop for file in '("view.lisp" "actions.lisp")
        for expected in (list (design-session-source session)
                              (design-session-actions session))
        unless (equal expected (design-disk session file))
          do (error "~A changed on disk. Reload before editing." file)))

(defun replace-design-text (session file text)
  (objects:replace-file (design-path session file) (objects:octets text)))

(defun save-design (session doc &optional edited)
  "Write a single view.lisp under the project lock. Keep source edits verbatim."
  (let* ((dir (design-session-directory session))
         (name (design-session-name session))
         (source (or edited
                     (and (not (design-session-legacy session))
                          (equal doc (design-session-document session)) (design-session-source session))
                     (if (and (design-session-source session) (not (design-session-legacy session)))
                         (b:update-view (design-session-source session) doc name)
                         (b:view-source doc name)))))
    (unless (equal source (design-session-source session))
      (b:read-view source name (getf doc :name)))
    (ensure-directories-exist (design-path session "view.lisp"))
    (objects:locked
     dir
     (lambda ()
       (check-design-head session)
       (unless (design-session-source session)
         (let ((files (b:project-files doc name)))
           (dolist (pair files)
             (when (file-entry (design-path session (car pair)))
               (error "Choose an empty project directory")))
           (loop for (file . content) in files
                 unless (equal file "view.lisp") do
                   (publish-new (design-path session file) content))
           (setf (design-session-actions session) (cdr (assoc "actions.lisp" files :test #'equal)))))
       (unless (equal source (design-session-source session))
         (replace-design-text session "view.lisp" source))
       (setf (design-session-source session) source (design-session-legacy session) nil))))
  (setf (design-session-document session) doc)
  (reset-design-caches session)
  (note (title "Saved ~A" (design-path session "view.lisp"))))

(defun design-snapshot (session)
  (cons (design-session-document session)
        (unless (design-session-legacy session) (design-session-source session))))

(defun commit-design (session doc &optional id edited)
  (let ((old (design-snapshot session)))
    (when (or edited (not (equal doc (car old))))
      (save-design session doc edited)
      (push old (design-session-past session))
      (when (nthcdr 49 (design-session-past session))
        (setf (cdr (nthcdr 49 (design-session-past session))) nil))
      (setf (design-session-future session) nil))
    (when id (setf (design-session-selected session) id))))

(defun design-history (session undo)
  (let ((old (design-snapshot session))
        (stack (if undo (design-session-past session) (design-session-future session))))
    (when stack
      (save-design session (caar stack) (cdar stack))
      (if undo
          (progn (pop (design-session-past session)) (push old (design-session-future session)))
          (progn (pop (design-session-future session)) (push old (design-session-past session)))))))

(defun create-application (app template)
  "Create an independent ASDF project in the default user workspace."
  (let* ((name (desk-project-name (a:app-value app))) (slug (design-slug name))
         (file (merge-pathnames (title "projects/~A/~A.json" slug slug) *studio-dir*)))
    (when (or (probe-file file) (probe-file (design-directory file)))
      (error "That project exists. Open it or choose another name."))
    (when (and (dirty-p) (or (past *work*) (saved *work*))) (error "Save the current scene first"))
    (project-switch app "new-project" (namestring file))
    (let* ((desk (a:app-value app)) (session (open-design *path* template)))
      (save-design session (design-session-document session))
      (setf (desk-page desk) :design (desk-designer desk) session
            (design-session-tab session) (if (eq template :art) :art :interface)))))

(defun release-design (session)
  (when (and session (design-session-instance session))
    (ui:detach (design-session-instance session))
    (setf (design-session-instance session) nil)))

(defun run-design (app session)
  "Run trusted project code as an embedded child, preserving real event ownership."
  (when (design-session-instance session)
    (release-design session) (return-from run-design))
  (save-design session (design-session-document session))
  (b:walk-controls
   (design-session-document session)
   (lambda (node parent depth)
     (declare (ignore parent depth))
     (let ((id (getf node :id)))
       (when (and (member (getf node :kind) '(:button :field))
                  (or (uiop:string-prefix-p "design-" id)
                      (member-of id '("studio" "undo" "redo" "theme"))))
         (error "Rename ~S before running inside Studio. It conflicts with an editor control." id)))))
  (let* ((name (design-session-name session)) (package (string-upcase (title "lge-project-~A" name)))
         (child
           (let ((*package* *package*))
             (load (make-string-input-stream (design-session-actions session)))
             (load (make-string-input-stream (design-session-source session)))
             (uiop:symbol-call package "MAKE-APPLICATION"))))
    (ui:with-view (host child) (a:app-controls host))
    (ui:attach (a:app-scene app) child)
    (setf (design-session-instance session) child)
    (note "Running the generated view and actions.lisp locally")))

(defun save-actions (session text)
  "Explicitly edit the hand-written file after a revision check."
  (objects:locked (design-session-directory session)
    (lambda ()
      (check-design-head session)
      (replace-design-text session "actions.lisp" text)
      (setf (design-session-actions session) text)))
  (note "Saved actions.lisp. Run to load the new definitions."))

(defun current-design-source (session)
  (ecase (design-session-file session)
    (:view (or (design-session-source session) "Render to create view.lisp"))

    (:actions (or (design-session-actions session) "Render to create actions.lisp"))))

(defun export-design (session)
  "Build the same two files as Run, from an immutable snapshot."
  (save-design session (design-session-document session))
  (build-production
   (design-session-name session)
   (lambda (dir name)
     (publish-new (merge-pathnames "actions.lisp" dir) (design-session-actions session))
     (publish-new (merge-pathnames "view.lisp" dir) (design-session-source session))
     (application-builder dir name "interface"))
   t))

(defun design-proposal (session op)
  "Exchange a revision-pinned design with a teammate without executing project code."
  (ecase op
    (:stage
     (let ((proposal (design-disk session "proposal.lisp")))
       (unless proposal (error "Put a proposed view.lisp beside yours as proposal.lisp"))
       (setf (design-session-proposal session) (b:read-view proposal (design-session-name session) (getf (design-session-document session) :name))
             (design-session-proposal-base session) (design-revision session))))
    (:dismiss (setf (design-session-proposal session) nil))
    (:accept
     (unless (and (design-session-proposal session)
                  (equal (design-revision session) (design-session-proposal-base session)))
       (error "The working revision changed. Inspect this proposal again."))
     (check-design-head session)
     (commit-design session (design-session-proposal session))
     (setf (design-session-proposal session) nil))))
