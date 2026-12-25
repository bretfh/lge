(in-package #:lisp-graphics/studio/native)

(defstruct design-session
  path project system file (texts (make-hash-table :test 'equal))
  document class package view legacy source trouble
  (selected "start") (layer 0) (tool :move) (size 5) (color #xffd597)
  tree inspected (mode :layout) (state :normal) (scope :id)
  (left 228) (right 284) (bottom 210) gesture scratch spans
  past future (tab :interface) jump
  program screens shown (length 0)
  systems windows proposal proposal-base (output "") (zoom 1))

(defstruct pane host screen (elapsed 0) halted size focused)

(defun project-definition (path)
  (let ((dir (design-directory path)) (own (make-pathname :type "asd" :defaults path)))
    (cond ((uiop:directory-exists-p dir) (design-system dir))
          ((uiop:file-exists-p own) own))))

(defun design-session-directory (session)
  (cond ((design-session-view session) (uiop:pathname-directory-pathname (design-session-view session)))
        ((design-session-project session) (studio:project-directory (design-session-project session)))
        (t (uiop:pathname-directory-pathname (design-session-path session)))))

(defun design-path (session file)
  (merge-pathnames file (design-session-directory session)))

(defun design-disk (session file)
  (let ((path (design-path session file)))
    (when (uiop:file-exists-p path) (uiop:read-file-string path :external-format :utf-8))))

(defun session-text (session path)
  (let ((texts (design-session-texts session)) (key (namestring path)))
    (or (gethash key texts) (setf (gethash key texts) (design-disk session path)))))

(defun forget-project (session)
  (clrhash (design-session-texts session))
  (setf (design-session-systems session) nil (design-session-windows session) nil))
(defun session-systems (session)
  (or (design-session-systems session)
      (setf (design-session-systems session) (studio:systems (design-session-project session)))))
(defun session-windows (session)
  (let ((known (design-session-windows session)))
    (if known (cdr known)
        (cdr (setf (design-session-windows session) (cons t (studio:windows (design-session-project session))))))))

(defun reset-design-caches (session)
  (setf (design-session-tree session) nil (design-session-inspected session) nil
        (design-session-spans session) nil (design-session-gesture session) nil
        (design-session-scratch session) nil)
  (let* ((doc (design-session-document session)) (layers (getf doc :layers)))
    (when doc
      (setf (design-session-layer session) (max 0 (min (1- (length layers)) (design-session-layer session))))
      (unless (ignore-errors (b:find-control doc (design-session-selected session)))
        (setf (design-session-selected session) (getf (getf doc :root) :id))))))

(defun window-title (session class)
  (if (member class '("main" "main-view") :test #'equal)
      (studio:project-name (design-session-project session))
      (string-capitalize (substitute #\Space #\- class))))

(defun read-window (session source)
  (setf (design-session-source session) source (design-session-legacy session) nil
        (design-session-trouble session) nil
        (design-session-document session)
        (handler-case
            (let ((old (and (uiop:string-prefix-p ";; Rendered from design.sexp" source)
                            (design-disk session "design.sexp"))))
              (cond (old
                     (unless (equal (design-disk session ".view-revision") (objects:content-id source))
                       (error "view.lisp and design.sexp disagree. Keep the one you want before editing here."))
                     (setf (design-session-legacy session) old)
                     (b:read-design old))
                    (t (b:read-view source (window-title session (design-session-class session))
                                    (design-session-class session)))))
          (error (e) (setf (design-session-trouble session) (princ-to-string e)) nil)))
  (reset-design-caches session))

(defun open-window (session window)
  (setf (design-session-class session) (studio:window-class window)
        (design-session-package session) (studio:window-package window)
        (design-session-view session) (studio:window-path window)
        (design-session-past session) nil (design-session-future session) nil
        (design-session-proposal session) nil)
  (let ((text (design-disk session (studio:window-path window))))
    (setf (gethash (namestring (studio:window-path window)) (design-session-texts session)) text)
    (read-window session text)))

(defun layout-file () (merge-pathnames ".lge-layout.cache" *studio-dir*))

(defun open-design (path)
  (let* ((file (project-definition path)) (project (when file (studio:open-project file)))
         (session (make-design-session :path path :project project)))
    (when project
      (let ((window (first (studio:windows project))))
        (setf (design-session-system session) (studio:system-name (studio:system project))
              (design-session-file session) (studio:project-file project))
        (if window (progn (open-window session window)
                          (setf (design-session-file session) (studio:window-path window)))
            (setf (design-session-tab session) :lisp))))
    (ignore-errors
     (destructuring-bind (l r h) (mapcar #'parse-integer (uiop:split-string (uiop:read-file-string (layout-file))))
       (when (and (<= 160 l 450) (<= 190 r 450) (<= 72 h 400))
         (setf (design-session-left session) l (design-session-right session) r
               (design-session-bottom session) h))))
    session))

(defun designer (desk)
  (let ((session (desk-designer desk)))
    (if (and session (equal *path* (design-session-path session))) session
        (setf (desk-designer desk) (open-design *path*)))))

(defun reload-design (session)
  (let ((new (open-design (design-session-path session))) (class (design-session-class session)))
    (setf (design-session-program new) (design-session-program session)
          (design-session-screens new) (design-session-screens session)
          (design-session-shown new) (design-session-shown session)
          (design-session-output new) (design-session-output session)
          (design-session-tab new) (design-session-tab session))
    (when (and class (design-session-project new))
      (let ((window (find class (studio:windows (design-session-project new)) :key #'studio:window-class :test #'equal)))
        (when window (open-window new window))))
    (when (and (design-session-file session) (uiop:file-exists-p (design-session-file session)))
      (setf (design-session-file new) (design-session-file session)))
    new))

(defun design-revision (session) (objects:content-id (or (design-session-source session) "")))

(defun replace-design-text (session file text)
  (objects:replace-file (design-path session file) (objects:octets text)))

(defun write-source (session path old text)
  (handler-bind ((error (lambda (e) (error "~A" e))))
    (let ((project (design-session-project session)))
      (studio:write-change project (make-instance 'studio:save-file :project project :path path :before old :text text))))
  (forget-project session)
  (setf (gethash (namestring path) (design-session-texts session)) text))

(defun save-design (session doc &optional edited)
  (let* ((old (design-session-source session)) (class (design-session-class session))
         (source (cond (edited)
                       ((design-session-legacy session) (b:view-source doc (design-session-package session) class))
                       ((equal doc (design-session-document session)) old)
                       (t (b:update-view old doc class)))))
    (unless (or edited (equal source old)) (b:read-view source (getf doc :name) class))
    (write-source session (design-session-view session) old source)
    (setf (design-session-source session) source (design-session-legacy session) nil
          (design-session-document session) doc)
    (when edited (read-window session source))
    (reset-design-caches session)
    (note (title "Saved ~A" (file-namestring (design-session-view session))))))

(defun design-snapshot (session)
  (cons (design-session-document session) (design-session-source session)))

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

(defun save-source (session path text old)
  (cond ((equal path (design-session-view session))
         (unless (equal old (design-session-source session)) (error "This window changed. Reload it first."))
         (commit-design session nil nil text))
        (t (when (equal "asd" (pathname-type path))
             (handler-case (lisp-graphics/source:read-tree text)
               (error (e) (error "Keep the .asd readable before saving. ~A" e))))
           (write-source session path old text)
           (note (title "Saved ~A" (file-namestring path))))))

(defun trusted-file () (merge-pathnames ".lge-trusted.cache" *studio-dir*))
(defun trusted-projects ()
  (ignore-errors (coerce (json:parse (uiop:read-file-string (trusted-file))) 'list)))
(defun trusted-p (project)
  (member (namestring (studio:project-file project)) (trusted-projects) :test #'equal))
(defun trust-project (project)
  (unless (trusted-p project)
    (objects:replace-file (ensure-directories-exist (trusted-file))
                          (objects:octets (json:stringify (coerce (cons (namestring (studio:project-file project))
                                                                        (trusted-projects))
                                                                  'vector))))))

(defun create-application (app template)
  (let* ((desk (a:app-value app)) (folder (project-folder desk)))
    (when (and (dirty-p) (or (past *work*) (saved *work*))) (error "Save the current scene first"))
    (let ((project (studio:new-project (desk-project-name desk) :template template
                                       :in folder)))
      (trust-project project)
      (project-switch app "open-system" (namestring (studio:project-file project)))
      (let ((session (designer (a:app-value app))))
        (setf (desk-project-folder (a:app-value app)) folder)
        (when (eq template :illustration) (setf (design-session-tab session) :art))))))

(defun release-screen (session pane)
  (setf (design-session-screens session) (remove pane (design-session-screens session)))
  (when (eq (pane-host pane) (design-session-shown session))
    (let ((next (first (design-session-screens session))))
      (setf (design-session-shown session) (and next (pane-host next)))))
  (embed:close-screen (pane-screen pane)))

(defun release-design (session)
  (when session
    (when (design-session-program session) (studio:stop (design-session-program session)))
    (dolist (entry (design-session-screens session)) (release-screen session entry))))

(defun run-design (session kind)
  (let* ((project (or (design-session-project session) (error "Create or open a project first")))
         (system (studio:system project (design-session-system session)))
         (name (studio:system-name system))
         (class (design-session-class session)) (package (design-session-package session)))
    (when (and (eq kind :run) (null (studio:system-entry-point system)))
      (if (and package (uiop:string-prefix-p "lge-project-" package))
          (setf kind :view)
          (progn (setf (design-session-tab session) :lisp)
                 (error "~A has no entry point. Enter the function that starts it, such as ~A:start." name name))))
    (release-design session)
    (trust-project project)
    (setf (design-session-length session) 0
          (design-session-program session)
          (ecase kind
            (:run (studio:run project :system name))
            (:test (studio:test project :system name))
            (:view
             (unless class (error "Choose a window first"))
             (studio:run project :system name
                                 :function (lambda ()
                                             (let ((class (uiop:find-symbol* (string-upcase class) (string-upcase package))))
                                               (app:run (lambda () (make-instance class)) :backend :sdl :title package
                                                                                          :width 960 :height 640)))))))
    (setf (design-session-tab session) :running)
    (note (title "~A ~A" (ecase kind (:run "Running") (:test "Testing") (:view "Showing")) name))))

(defun adopt-host (session host)
  (let ((pane (make-pane :host host :screen (embed:open-screen host))))
    (setf (design-session-screens session) (append (design-session-screens session) (list pane)))
    (unless (design-session-shown session) (setf (design-session-shown session) host))
    pane))

(defun drive-screen (session pane &optional events seconds)
  (let ((ok (studio:drive-host (design-session-program session) (pane-host pane) :events events :seconds seconds)))
    (setf (pane-halted pane) (not ok) (pane-elapsed pane) 0)
    (when ok (embed:update-screen (pane-screen pane)))))

(defun running-app-p (session)
  (and (design-session-program session) (eq :running (studio:program-status (design-session-program session)))))

(defun tick-program (app session dt)
  (let ((program (design-session-program session)))
    (when program
      (dolist (pane (design-session-screens session))
        (unless (member (pane-host pane) (studio:program-hosts program))
          (release-screen session pane)
          (a:invalidate app)))
      (dolist (host (studio:program-hosts program))
        (when (rt:running-p host)
          (tick-pane app session (or (find-pane session host) (adopt-host session host)) dt)))
      (let ((state (list (length (studio:program-output program)) (studio:program-status program))))
        (unless (equal state (design-session-length session))
          (setf (design-session-length session) state
                (gethash "design-console" (a::app-scrolls app)) 1000000)
          (a:invalidate app))))))

(defun design-proposal (session op)
  (ecase op
    (:stage
     (let ((proposal (design-disk session "proposal.lisp")))
       (unless proposal (error "Put a teammate's file beside yours as proposal.lisp"))
       (setf (design-session-proposal session)
             (b:read-view proposal (getf (design-session-document session) :name) (design-session-class session))
             (design-session-proposal-base session) (design-revision session))))
    (:dismiss (setf (design-session-proposal session) nil))
    (:accept
     (unless (and (design-session-proposal session)
                  (equal (design-revision session) (design-session-proposal-base session)))
       (error "The working revision changed. Inspect this proposal again."))
     (commit-design session (design-session-proposal session))
     (setf (design-session-proposal session) nil))))

(defun change-lines (before after)
  (let* ((old (uiop:split-string (or before "") :separator '(#\Newline)))
         (new (uiop:split-string (or after "") :separator '(#\Newline)))
         (head (or (mismatch old new :test #'equal) (length old)))
         (tail (min (- (length old) head) (- (length new) head)
                    (- (length old) (or (mismatch old new :test #'equal :from-end t) 0)))))
    (append (loop for line in (subseq old head (- (length old) tail)) collect (cons :removed line))
            (loop for line in (subseq new head (- (length new) tail)) collect (cons :added line)))))

(defun change-panel (app change)
  (a:dialog app "change"
            (lambda (a)
              (declare (ignore a))
              (a:column
               (list (a:caption (studio:change-label change) :style :heading :h 34)
                     (a:scroll "change-lines"
                               (loop for (path before after) in (studio:change-files change)
                                     append (cons (a:caption (title "~A~A" (file-namestring path)
                                                                    (cond ((null before) "   new") ((null after) "   removed") (t "")))
                                                             :fg :accent :w :grow)
                                                  (when before
                                                    (loop for (kind . line) in (and after (change-lines before after))
                                                          collect (a:caption (title "~A ~A" (if (eq kind :added) "+" "-") line)
                                                                             :style :code :w :grow
                                                                             :fg (if (eq kind :added) :accent :warn))))))
                               24)
                     (a:row (list (a:gap) (a:button "keep" "Cancel" '(:panel :cancel) :w 96)
                                  (a:button "confirm" "Apply" '(:design :apply) :arg change :w 96 :style :primary))
                            :h 36 :gap 8))
               :w :grow :h :grow :pad 18 :gap 10 :bg :bar))
            640 330))

(defun project-edit (session kind arg)
  (let* ((project (or (design-session-project session) (error "Create or open a project first")))
         (system (design-session-system session)) (file (selected-component session))
         (name (and file (studio:source-file-name file))))
    (when (and (member kind '(:rename :remove)) (null file)) (error "Select a file of ~A first" system))
    (ecase kind
      (:add-file (studio:add-file project arg :system system :preview t))
      (:add-window (studio:add-file project arg :system system :template :window :preview t))
      (:rename (studio:rename-file project name arg :system system :preview t))
      (:remove (studio:remove-file project name :system system :preview t))
      (:use (studio:add-dependency project arg :system system :preview t))
      (:unuse (studio:remove-dependency project arg :system system :preview t))
      (:entry (studio:set-entry-point project arg :system system :preview t))
      (:add-system (studio:add-system project arg :preview t)))))

(defun selected-component (session &optional system)
  (when (design-session-project session)
    (find (design-session-file session)
          (studio:system-files (or system (studio:system (design-session-project session) (design-session-system session))))
          :key #'studio:source-file-path :test #'uiop:pathname-equal)))

(defun apply-project-change (session change &optional undo)
  (let ((project (design-session-project session)))
    (if undo (setf change (studio:undo project)) (studio:apply-change project change))
    (forget-project session)
    (let ((names (mapcar #'studio:system-name (studio:systems project)))
          (new (find-if (lambda (f) (if undo (second f) (and (null (second f)) (third f)))) (studio:change-files change))))
      (unless (member (design-session-system session) names :test #'equal)
        (setf (design-session-system session) (first names)))
      (when new (setf (design-session-file session) (first new)))
      (unless (uiop:file-exists-p (design-session-file session))
        (setf (design-session-file session) (studio:project-file project))))
    (let* ((windows (studio:windows project))
           (window (or (find (design-session-file session) windows :key #'studio:window-path :test #'uiop:pathname-equal)
                       (find (design-session-class session) windows :key #'studio:window-class :test #'equal)
                       (first windows))))
      (cond ((null window) (setf (design-session-document session) nil (design-session-class session) nil
                                 (design-session-view session) nil))
            ((or undo (not (equal (studio:window-class window) (design-session-class session))))
             (open-window session window))))
    (note (title "~A ~A" (if undo "Undid" "Done.") (studio:change-label change)))))

(defun find-pane (session host) (find host (design-session-screens session) :key #'pane-host))

(defun tick-pane (app session pane dt)
  (let* ((program (design-session-program session)) (host (pane-host pane)) (screen (pane-screen pane))
         (size (pane-size pane)) (delay (embed:screen-delay screen)))
    (incf (pane-elapsed pane) dt)
    (when (and size (studio:with-program (program) (apply #'embed:resize-screen screen size)))
      (embed:update-screen screen)
      (a:invalidate app))
    (when (and (pane-focused pane) (not (equal "running" (a:app-focus app))))
      (setf (pane-focused pane) nil)
      (drive-screen session pane '((:blur))))
    (when (and size (not (pane-halted pane))
               (or (rt:pending-p host) (and delay (<= delay (pane-elapsed pane)))))
      (drive-screen session pane nil (pane-elapsed pane))
      (a:invalidate app))))
