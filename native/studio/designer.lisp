(in-package #:lisp-graphics/studio/native)

(defclass designer (a:ui-scene)
  ((path :initarg :path :reader designer-path)
   (project :initarg :project :accessor designer-project)
   (system :initform nil :accessor designer-system)
   (file :initform nil :accessor designer-file)
   (window :initform nil :accessor designer-window)
   (design :initform nil :accessor designer-design)
   (trouble :initform nil :accessor designer-trouble)
   (loader :initform nil :accessor designer-loader)
   (page :initform nil :accessor designer-page)
   (changed :initform nil :accessor designer-changed)
   (conflicts :initform nil :accessor designer-conflicts)
   (consequences :initform nil :accessor designer-consequences)
   (looked :initform 0 :accessor designer-looked)
   (tabs :initform nil :accessor designer-tabs)
   (tab :initform nil :accessor designer-tab)
   (systems :initform nil :accessor designer-systems)
   (windows :initform nil :accessor designer-windows)
   (left :initform 228 :accessor dock-left)
   (right :initform 284 :accessor dock-right)
   (bottom :initform 210 :accessor dock-bottom)))

(defclass design-page (a:ui-scene) ())

(defgeneric page-title (page))
(defgeneric page-shown-p (page) (:method ((page design-page)) t))
(defgeneric rail (page) (:method ((page design-page)) nil))
(defgeneric middle (page))
(defgeneric fields (page) (:method ((page design-page)) nil))
(defgeneric hint (page))
(defgeneric refresh (page) (:method ((page design-page)) nil))
(defgeneric page-key (page code command) (:method ((page design-page) code command) (declare (ignore code command)) nil))
(defgeneric perform (page verb arg))

(defun page-designer (page) (core:parent page))
(defun page-design (page) (designer-design (page-designer page)))
(defun page-app (page) (core:context page))
(defun page-name (page) (string-downcase (page-title page)))
(defun design-pages (designer) (core:children designer))
(defun page-of (designer class) (find-if (lambda (page) (typep page class)) (design-pages designer)))

(defun show-page (designer class) (setf (designer-page designer) (page-of designer class)))

(defmethod a:action ((page design-page) app verb arg) (handle-action app verb arg))
(defmethod a:action ((designer designer) app verb arg) (handle-action app verb arg))

(defun design-action (app action arg)
  (destructuring-bind (verb &optional key) (rest action)
    (when (a:app-overlay app) (a:dialog app nil nil 0 0))
    (perform (designer-page (designer (a:app-value app))) verb (if key (list key arg) arg))))

(defmethod perform ((page design-page) verb arg) (perform (page-designer page) verb arg))

;;; Files and history

(defun designer-directory (designer)
  (if (designer-project designer) (studio:project-directory (designer-project designer))
      (uiop:pathname-directory-pathname (designer-path designer))))

(defun disk-text (path) (when (uiop:file-exists-p path) (uiop:read-file-string path :external-format :utf-8)))

(defun file-text (designer path) (ed:text (studio:buffer (designer-project designer) path)))

(defun window-text (designer) (file-text designer (studio:window-path (designer-window designer))))

(defun loaded-p (designer)
  (let* ((window (designer-window designer)) (package (and window (find-package (string-upcase (studio:window-package window))))))
    (and package (find-symbol (string-upcase (studio:window-class window)) package)
         (find-class (find-symbol (string-upcase (studio:window-class window)) package) nil))))

(defun read-window (designer)
  (setf (values (designer-design designer) (designer-trouble designer))
        (if (designer-window designer)
            (handler-case (values (b:read-design (window-text designer) (studio:window-class (designer-window designer))) nil)
              (error (e) (values nil (princ-to-string e))))
            (values nil nil)))
  (mapc #'refresh (design-pages designer)))

(defun open-window (designer window)
  (setf (designer-window designer) window)
  (when window (setf (designer-file designer) (studio:window-path window)))
  (read-window designer)
  (load-window designer))

(defun load-window (designer)
  (when (and (designer-window designer) (not (loaded-p designer)) (trusted-p (designer-project designer)))
    (setf (designer-loader designer)
          (studio:start-program (make-instance 'studio:load-run :project (designer-project designer)
                                                                :system (designer-system designer))))))

(defun reread (designer)
  (let ((project (designer-project designer)) (window (designer-window designer)))
    (setf (designer-conflicts designer) (studio:reload-files project))
    (setf (designer-systems designer) (studio:systems project) (designer-windows designer) (studio:windows project))
    (unless (find (designer-system designer) (designer-systems designer) :key #'studio:system-name :test #'equal)
      (setf (designer-system designer) (studio:system-name (studio:system project))))
    (flet ((same (a) (and window (equal (studio:window-class a) (studio:window-class window))
                          (uiop:pathname-equal (studio:window-path a) (studio:window-path window)))))
      (setf (designer-window designer) (or (find-if #'same (designer-windows designer)) (first (designer-windows designer)))))
    (unless (and (designer-file designer) (uiop:file-exists-p (designer-file designer)))
      (setf (designer-file designer) (studio:project-file project)))
    (read-window designer)))

(defun install-files (designer files)
  (dolist (file files)
    (destructuring-bind (path before after) file
      (when (and before after (equal "lisp" (pathname-type path)) (loaded-p designer))
        (setf (designer-consequences designer) (append (designer-consequences designer) (studio:install-changes before after))))))
  (refresh-running designer))

(defun take-changes (designer)
  (let ((files (shiftf (designer-changed designer) nil)))
    (when files
      (reread designer)
      (install-files designer files))))

(defun apply-edit (designer change)
  (studio:apply-change (designer-project designer) change)
  (note (studio:change-label change))
  (take-changes designer))

(defun unsaved-names (desk)
  (let ((designer (desk-designer desk)))
    (when (and designer (designer-project designer))
      (mapcar #'file-namestring (studio:unsaved-files (designer-project designer))))))

(defun write-file (designer path text)
  (when (equal "asd" (pathname-type path))
    (handler-case (lisp-graphics/source:read-tree text)
      (error (e) (error "Keep the .asd readable before saving. ~A" e))))
  (apply-edit designer (make-instance 'studio:save-file :project (designer-project designer) :path path :text text
                                                        :before (ed::original (studio:buffer (designer-project designer) path)))))

(defun edit-window (designer text)
  (b:read-design text (studio:window-class (designer-window designer)))
  (write-file designer (studio:window-path (designer-window designer)) text))

(defgeneric step-history (designer undo)
  (:method ((designer designer) undo)
    (let ((change (funcall (if undo #'studio:undo #'studio:redo) (designer-project designer))))
      (when change
        (note (title "~A: ~A" (if undo "Undid" "Redid") (studio:change-label change)))
        (take-changes designer)))))

;;; Trust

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

(defun ask (app question verb arg)
  (a:dialog app "ask"
            (lambda (a)
              (declare (ignore a))
              (a:column (list (a:caption question :w :grow :h 48)
                              (a:row (list (a:gap) (a:button "keep" "Cancel" '(:panel :cancel) :w 96)
                                           (a:button "confirm" "Continue" (list :design verb) :arg arg :w 110 :style :primary))
                                     :h 36 :gap 8))
                        :w :grow :h :grow :pad 18 :gap 10 :bg :bar))
            640 140))

;;; Opening

(defun project-definition (path)
  (let ((own (make-pathname :type "asd" :defaults path)) (inside (uiop:ensure-directory-pathname (make-pathname :type "ui" :defaults path))))
    (cond ((uiop:file-exists-p own) own)
          ((uiop:directory-exists-p inside) (first (uiop:directory-files inside "*.asd"))))))

(defun layout-file () (merge-pathnames ".lge-layout.cache" *studio-dir*))

(defun open-design (path)
  (let* ((file (project-definition path)) (project (when file (studio:open-project file)))
         (designer (make-instance 'designer :path path :project project)))
    (dolist (class '(interface-page art-page lisp-page review-page running-page))
      (core:attach designer (make-instance class)))
    (show-page designer 'interface-page)
    (setf (designer-tabs designer) (mapcar #'make-instance '(console-tab inspector-tab watch-tab thread-tab profile-tab package-tab help-tab))
          (designer-tab designer) (first (designer-tabs designer)))
    (when project
      (setf (studio:project-listener project)
            (lambda (files) (setf (designer-changed designer) (append (designer-changed designer) files))))
      (setf (designer-system designer) (studio:system-name (studio:system project))
            (designer-file designer) (studio:project-file project))
      (reread designer)
      (if (designer-window designer) (open-window designer (designer-window designer)) (show-page designer 'lisp-page)))
    (ignore-errors
     (destructuring-bind (l r h) (mapcar #'parse-integer (uiop:split-string (uiop:read-file-string (layout-file))))
       (when (and (<= 160 l 450) (<= 190 r 450) (<= 72 h 400))
         (setf (dock-left designer) l (dock-right designer) r (dock-bottom designer) h))))
    designer))

(defgeneric designer (owner)
  (:method ((designer designer)) designer)
  (:method ((page design-page)) (page-designer page))
  (:method ((desk desk))
    (let ((designer (desk-designer desk)))
      (if (and designer (equal *path* (designer-path designer))) designer
          (let ((new (open-design *path*)))
            (when designer (core:detach designer))
            (core:attach (a:app-scene *editor*) new)
            (setf (desk-designer desk) new))))))

(defmethod core:leave ((designer designer) host)
  (declare (ignore host))
  (stop-running designer)
  (when (designer-loader designer) (studio:stop (designer-loader designer))))

(defun look-for-changes (designer seconds)
  (when (and (designer-project designer) (< 1 (incf (designer-looked designer) seconds)))
    (setf (designer-looked designer) 0)
    (multiple-value-bind (conflicts changed) (studio:reload-files (designer-project designer))
      (unless (and (null changed) (equal conflicts (designer-conflicts designer)))
        (reread designer)
        (core:invalidate designer)))))

(defmethod core:advance ((designer designer) seconds)
  (handler-case
      (progn (take-changes designer)
             (look-for-changes designer seconds)
             (when (advance-tab (designer-tab designer) designer seconds) (core:invalidate designer)))
    (error (e) (setf (desk-problem (a:app-value (core:context designer))) (princ-to-string e)) (core:invalidate designer)))
  (let ((loader (designer-loader designer)))
    (when (and loader (not (eq :running (studio:program-status loader))))
      (setf (designer-loader designer) nil
            (designer-trouble designer) (when (eq :failed (studio:program-status loader))
                                          (princ-to-string (studio:program-problem loader))))
      (core:invalidate designer))))

(defun create-application (app template)
  (let* ((desk (a:app-value app)) (folder (project-folder desk)))
    (when (and (dirty-p) (or (past *work*) (saved *work*))) (error "Save the current scene first"))
    (let ((project (studio:new-project (desk-project-name desk) :template template :in folder)))
      (trust-project project)
      (project-switch app "open-system" (namestring (studio:project-file project)))
      (setf (desk-project-folder (a:app-value app)) folder)
      (let ((designer (designer (a:app-value app))))
        (when (and (designer-design designer) (b:artworks (window-text designer))) (show-page designer 'art-page))))))

;;; Controls shared by the pages

(defun db-button (id label op &optional arg (style :button) (width :grow) disabled (height 34))
  (a:button (title "design-~A" id) label (list :design op) :arg arg :style style :w width :h height :disabled disabled))
(defun db-field (id label op text &optional key)
  (a:row (list (a:caption label :w 78 :style :small)
               (a:field (title "design-~A" id) (princ-to-string text) (list :design op key) :w :grow)) :gap 4 :h 34 :w :grow))
(defun db-row (&rest widgets) (a:row widgets :h 34 :w :grow :gap 5))
(defun db-heading (label) (a:caption label :style :section :fg :subtle :h 24 :w :grow))
(defun mode-button (name label op value active &optional disabled)
  (db-button name label op value (if (eq value active) :active :quiet) :grow disabled))

(defun window-list (designer)
  (when (cdr (designer-windows designer))
    (cons (db-heading "WINDOWS")
          (loop for window in (designer-windows designer) for i from 0
                collect (db-button (title "window-~D" i) (studio:window-class window) :window window
                                   (if (eq window (designer-window designer)) :selected :item))))))

(defun message-pane (&rest widgets) (a:column widgets :pad 24 :gap 10 :w :grow :h :grow :bg :panel))

(defun window-prompt (designer)
  (cond ((null (designer-project designer))
         (message-pane (db-heading "NO PROJECT HERE")
                       (a:caption "Create or open one to design windows and write Lisp." :w :grow)
                       (a:button "studio-open" "Projects" :page :arg :studio :w 120 :style :primary)))
        ((null (designer-window designer))
         (message-pane (db-heading "NO WINDOWS YET")
                       (a:caption (title "Name one to add it to ~A." (designer-system designer)) :w :grow)
                       (db-field "new-window" "New window" :project "" 'window)))
        ((designer-loader designer)
         (message-pane (db-heading "LOADING") (a:caption (title "Compiling ~A" (designer-system designer)) :w :grow)))
        ((designer-trouble designer)
         (message-pane (db-heading (string-upcase (studio:window-class (designer-window designer))))
                       (a:column (lines-of (designer-trouble designer)) :w :grow)
                       (db-row (db-button "edit-code" "Edit as code" :file (studio:window-path (designer-window designer)) :primary 130)
                               (db-button "load" "Load again" :load nil :button 110) (a:gap))))
        (t (message-pane (db-heading (string-upcase (studio:window-class (designer-window designer))))
                         (a:caption "Showing this window loads the project. Its code gets your permissions." :w :grow)
                         (db-button "load" "Load and show" :load nil :primary 140)))))

;;; Layout

(defun page-rail (page side width items)
  (a:column (list (a:scroll (title "design-rail-~A-~A" (page-name page) side) (remove nil items) 38)) :bg :panel :h :grow :pad 10 :w width))

(defun design-divider (side)
  (a:control :id (title "design-divider-~(~A~)" side) :role :separator :bg :edge :drag (list :design :divider side)
             :w (if (eq side :bottom) :grow 5) :h (if (eq side :bottom) 5 :grow)))

(defmethod a:view ((page design-page) app)
  (let* ((designer (page-designer page)) (width (a:app-width app)) (rail (rail page)) (fields (fields page)))
    (a:row (append (when rail (list (page-rail page "left" (min (dock-left designer) (floor width 4)) rail) (design-divider :left)))
                   (list (middle page))
                   (when fields (list (design-divider :right)
                                      (page-rail page "right" (min (dock-right designer) (floor width 3)) fields))))
           :w :grow :h :grow)))

(defun toolbar (designer)
  (let* ((project (designer-project designer)) (page (designer-page designer)) (live (running-p designer)))
    (a:row
     (append
      (loop for p in (design-pages designer)
            when (page-shown-p p)
              collect (db-button (page-name p) (page-title p) :page p (if (eq p page) :active :tab) 86))
      (list (a:gap)
            (db-button "reload" "Reload" :reload nil :quiet 70)
            (db-button "export" "Export" :export nil :button 70 (null project))
            (db-button "test" "Test" :start 'studio:test-run :button 58 (or live (null project)))
            (db-button "view" "Show" :start 'window-run :button 62 (or live (null (designer-window designer))))
            (if live (db-button "stop" "Stop" :stop nil :primary 70)
                (db-button "run" "Run" :start 'studio:entry-run :primary 70 (null project)))))
     :gap 4 :h 46 :pad 6 :bg :bar)))

(defmethod a:view ((designer designer) app)
  (let ((project (designer-project designer)) (page (designer-page designer)))
    (a:column
     (list (toolbar designer)
           (a:embed page)
           (design-divider :bottom)
           (a:column
            (append
             (list (a:row (append
                           (loop for tab in (designer-tabs designer)
                                 collect (db-button (title "tab-~(~A~)" (tab-title tab)) (tab-title tab) :tab tab
                                                    (if (eq tab (designer-tab designer)) :active :tab) 82))
                           (list (a:caption (if project (title "~A   ~A" (designer-system designer) (hint page)) "") :style :small :w :grow)))
                          :h 32 :gap 4))
             (conflict-controls designer)
             (consequence-controls designer)
             (when (typep (designer-tab designer) 'console-tab) (problem-controls designer))
             (tab-view (designer-tab designer) designer))
            :h (min (floor (a:app-height app) 3) (dock-bottom designer)) :gap 2 :bg :panel :pad 6))
     :h :grow :w :grow :gap 2)))

(defun design-workspace (app) (a:embed (designer (a:app-value app))))

;;; Verbs every page understands

(defmethod perform ((designer designer) (verb (eql :page)) page)
  (setf (designer-page designer) page)
  (mapc #'refresh (design-pages designer)))
(defmethod perform ((designer designer) (verb (eql :window)) window) (open-window designer window))
(defmethod perform ((designer designer) (verb (eql :load)) arg)
  (declare (ignore arg))
  (trust-project (designer-project designer))
  (read-window designer)
  (load-window designer))
(defmethod perform ((designer designer) (verb (eql :file)) path) (show-source designer path))
(defmethod perform ((designer designer) (verb (eql :place)) place) (show-line designer (car place) (cdr place)))
(defmethod perform ((designer designer) (verb (eql :save)) arg)
  (declare (ignore arg))
  (dolist (path (studio:unsaved-files (designer-project designer)))
    (ed:save (studio:buffer (designer-project designer) path)))
  (take-changes designer))
(defmethod perform ((designer designer) (verb (eql :reload)) arg)
  (declare (ignore arg))
  (if (designer-project designer) (reread designer) (setf (desk-designer (a:app-value *editor*)) nil)))
(defmethod perform ((designer designer) (verb (eql :apply)) change)
  (apply-edit designer change)
  (let ((new (find-if (lambda (file) (and (null (second file)) (third file))) (studio:change-files change))))
    (when new
      (setf (designer-file designer) (first new))
      (let ((window (find (first new) (designer-windows designer) :key #'studio:window-path :test #'uiop:pathname-equal)))
        (when window (open-window designer window))))))
(defmethod perform ((designer designer) (verb (eql :export)) arg)
  (declare (ignore arg))
  (ask (core:context designer) "Build a program from this system? Building runs its code." :build nil))
(defmethod perform ((designer designer) (verb (eql :build)) arg)
  (declare (ignore arg))
  (build-system (designer-project designer) (designer-system designer)))
(defmethod perform ((designer designer) (verb (eql :divider)) drag)
  (destructuring-bind (side (kind x y &rest more)) drag
    (declare (ignore more))
    (let ((app (core:context designer)))
      (unless (eq kind :wheel)
        (ecase side
          (:left (setf (dock-left designer) (max 160 (min 450 x))))
          (:right (setf (dock-right designer) (max 190 (min 450 (- (a:app-width app) x)))))
          (:bottom (setf (dock-bottom designer) (max 72 (min 400 (- (a:app-height app) 36 y))))))
        (when (eq kind :up)
          (objects:replace-file (ensure-directories-exist (layout-file))
                                (objects:octets (title "~D ~D ~D" (dock-left designer) (dock-right designer) (dock-bottom designer)))))))))
