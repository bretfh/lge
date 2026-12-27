(in-package #:lisp-graphics/studio)

(defclass change ()
  ((project :initarg :project :reader change-project)
   (files :accessor change-files)))

(defgeneric change-label (change))
(defgeneric changes (change))

(defgeneric reference-after (change reference backward)
  (:documentation "What REFERENCE names once CHANGE is made, or undone when BACKWARD.")
  (:method (change reference backward) (declare (ignore change backward)) reference))

(defmethod initialize-instance :after ((change change) &key)
  (setf (change-files change)
        (remove-if (lambda (file) (same-content-p (second file) (third file))) (changes change))))

(defmethod print-object ((change change) stream)
  (print-unreadable-object (change stream :type t) (write-string (change-label change) stream)))

(defun journal-file (project) (merge-pathnames ".lge-save" (project-directory project)))
(defun data-file (path data)
  (files:replace-file path (files:octets (with-standard-io-syntax (prin1-to-string data)))))
(defun read-data (path)
  (let ((text (read-text path)))
    (when text (with-standard-io-syntax (let ((*read-eval* nil)) (ignore-errors (read-from-string text)))))))

(defvar *after-file-write* nil)
(defun put-files (files)
  (loop for (path nil after) in files do
    (cond (after (write-text path after)) ((uiop:file-exists-p path) (delete-file path)))
    (when *after-file-write* (funcall *after-file-write* path))))

(defun write-files (project files)
  (files:locked
   (project-directory project)
   (lambda ()
     (when (pending-save project) (error "A save was interrupted. Finish or restore it first."))
     (loop for (path before) in files
           unless (content-on-disk-p path before)
             do (error "~A changed on disk. Reload it first." (file-namestring path)))
     (when (rest files)
       (data-file (journal-file project) (loop for (path before after) in files collect (list (namestring path) before after))))
     (put-files files)
     (when (rest files) (delete-file (journal-file project)))))
  (told-of project files))

(defun told-of (project files)
  (loop for (path nil after) in files do (update-buffer project path (when (stringp after) after)))
  (when (project-listener project) (funcall (project-listener project) files)))

(defgeneric pending-save (project)
  (:method ((project project))
    (loop for (path before after) in (read-data (journal-file project))
          collect (list (uiop:parse-native-namestring path) before after))))

(defgeneric recover (project way)
  (:method ((project project) way)
    (let ((files
            (files:locked
             (project-directory project)
             (lambda ()
               (let ((files (loop for (path before after) in (pending-save project)
                                  unless (or (content-on-disk-p path before) (content-on-disk-p path after))
                                    do (error "~A changed after the interruption. Resolve it before recovery." (file-namestring path))
                                  collect (ecase way (:restore (list path after before)) (:finish (list path before after))))))
                 (when files
                   (put-files files)
                   (delete-file (journal-file project)))
                 files)))))
      (when files (told-of project files))
      files)))

(defun work-file (project) (merge-pathnames ".lge-work" (project-directory project)))
(defgeneric checkpoint (project)
  (:method ((project project))
    (let ((work (append (loop for (path before after) in (project-undecided project) collect (list (namestring path) before after))
                        (loop for path in (unsaved-files project) for buffer = (buffer project path)
                              unless (find path (project-undecided project) :key #'first :test #'uiop:pathname-equal)
                                collect (list (namestring path) (ed::original buffer) (ed:text buffer))))))
      (unless (equal work (unsaved-work project))
        (if work (data-file (work-file project) work)
            (uiop:delete-file-if-exists (work-file project)))))))
(defgeneric unsaved-work (project) (:method ((project project)) (read-data (work-file project))))
(defgeneric restore-work (project)
  (:method ((project project))
    (loop for (name before after) in (unsaved-work project) for path = (uiop:parse-native-namestring name)
          for buffer = (and (uiop:file-exists-p path) (buffer project path))
          for merged = (and buffer (merge-text before after (ed:text buffer)))
          if (null merged) collect (list path before after) into undecided
            else if (string/= merged (ed:text buffer))
                   do (ed:replace-range buffer 0 (length (ed:text buffer)) merged)
                   and collect path into restored
          finally (setf (project-undecided project) undecided)
                  (return (values restored undecided)))))
(defgeneric decide-work (project path way)
  (:method ((project project) path way)
    (destructuring-bind (path before after) (or (find path (project-undecided project) :key #'first :test #'uiop:pathname-equal) (error "~A has nothing to decide" path))
      (declare (ignore before))
      (ecase way
        (:file)
        (:mine (if (uiop:file-exists-p path)
                   (let ((buffer (buffer project path))) (ed:replace-range buffer 0 (length (ed:text buffer)) after))
                   (save-file project path after))))
      (setf (project-undecided project) (remove path (project-undecided project) :key #'first :test #'uiop:pathname-equal))
      (checkpoint project)
      path)))

(defgeneric write-change (project change)
  (:method ((project project) (change change)) (write-files project (change-files change)) change))

(defgeneric check-saved (project change)
  (:method ((project project) (change change))
    (dolist (path (unsaved-files project))
      (when (find path (change-files change) :key #'first :test #'uiop:pathname-equal)
        (error "Save ~A first" (file-namestring path))))))

(defgeneric apply-change (project change)
  (:method ((project project) (change change))
    (check-saved project change)
    (when (change-files change)
      (write-change project change)
      (push change (project-past project))
      (setf (project-future project) nil)
      (carry-selection project change nil))
    change))

(defgeneric can-undo-p (history) (:method ((project project)) (and (project-past project) t)))
(defgeneric can-redo-p (history) (:method ((project project)) (and (project-future project) t)))

(defgeneric travel (project change backward)
  (:method ((project project) (change change) backward)
    (write-files project (if backward (loop for (path before after) in (change-files change) collect (list path after before))
                             (change-files change)))))

(defgeneric undo (history)
  (:method ((project project))
    (let ((change (first (project-past project))))
      (when change
        (check-saved project change)
        (travel project change t)
        (push (pop (project-past project)) (project-future project))
        (carry-selection project change t)
        change))))

(defgeneric redo (history)
  (:method ((project project))
    (let ((change (first (project-future project))))
      (when change
        (check-saved project change)
        (travel project change nil)
        (push (pop (project-future project)) (project-past project))
        (carry-selection project change nil)
        change))))

(defun change (project class preview &rest initargs)
  (let ((change (apply #'make-instance class :project project initargs)))
    (if preview change (apply-change project change))))

(defclass save-file (change)
  ((path :initarg :path :reader change-path)
   (before :initarg :before)
   (text :initarg :text :reader change-text)))

(defmethod check-saved ((project project) (change save-file)) nil)
(defmethod change-label ((change save-file)) (format nil "Edit ~A" (file-namestring (change-path change))))
(defmethod changes ((change save-file))
  (with-slots (path before text) change
    (list (list path (if (slot-boundp change 'before) before (read-text path)) text))))

(defun save-file (project path text &key preview)
  (change project 'save-file preview :path path :text text))

(defclass system-change (change)
  ((system :initarg :system :initform nil :reader change-system)))

(defgeneric definition-after (change))
(defgeneric other-files (change) (:method ((change system-change)) nil))

(defmethod shared-initialize :after ((change system-change) slots &key)
  (declare (ignore slots))
  (with-slots (project system) change
    (unless (typep system 'system) (setf system (system project system)))))

(defmethod changes ((change system-change))
  (let ((after (definition-after change)))
    (source:read-tree after)
    (cons (list (project-file (change-project change)) (system-text (change-system change)) after)
          (other-files change))))

(defun add-option (system key value)
  (let* ((text (system-text system)) (end (source:form-end (car (last (source:form-items (system-form system))))))
         (comment (source:comment-after text end)))
    (source:splice text (or comment end) (or comment (1- (source:form-end (system-form system))))
                   (format nil "~%  ~A ~A" key value))))

(defun add-item (system key item)
  (let* ((text (system-text system)) (list (list-option text (system-form system) key))
         (any (source:option text (items-of text (system-form system)) key)))
    (cond (list (source:insert-item text list item))
          ((null any) (add-option system key (format nil "(~A)" item)))
          ((equal "nil" (source:token text any)) (source:replace-form text any (format nil "(~A)" item)))
          (t (error "~A in ~A is computed. Edit the .asd as code." key (system-name system))))))

(defun file-name (name)
  (let ((name (if (uiop:string-suffix-p name ".lisp") (subseq name 0 (- (length name) 5)) name)))
    (mapc #'check-name (uiop:split-string name :separator "/"))
    name))

(defclass add-file (system-change)
  ((name :initarg :name :reader change-name)
   (template :initarg :template :initform :blank)))

(defmethod shared-initialize :after ((change add-file) slots &key)
  (declare (ignore slots))
  (with-slots (name template) change
    (setf name (file-name name) template (template template))))

(defun added-path (change)
  (uiop:subpathname (system-directory (change-system change)) (change-name change) :type "lisp"))

(defmethod change-label ((change add-file)) (format nil "Add ~A" (change-name change)))

(defmethod definition-after ((change add-file))
  (with-slots (project system name template) change
    (when (uiop:file-exists-p (added-path change)) (error "~A exists" (added-path change)))
    (when (find name (system-files system) :key #'source-file-name :test #'equal)
      (error "~A already has a component named ~A" (system-name system) name))
    (let* ((owner (nth-value 1 (project-package project (system-name system))))
           (components (list-option (system-text system) (system-form system) ":components"))
           (beside (and owner components (not (system-serial-p system))
                        (= (source:form-start (source-file-owner owner)) (source:form-start components))
                        (source-file-name owner)))
           (after (add-item system ":components" (format nil "(:file ~S~@[ :depends-on (~S)~])" name beside))))
      (dolist (use (template-uses template) after)
        (let ((now (system project (system-name system) after)))
          (unless (member use (system-depends-on now) :test #'equal)
            (setf after (add-item now ":depends-on" (format nil "~S" use)))))))))

(defmethod other-files ((change add-file))
  (with-slots (project system name template) change
    (multiple-value-bind (package owner) (project-package project (system-name system))
      (list (list (added-path change) nil
                  (file-text template project name (or package (system-name system))
                             (and owner (read-text (source-file-path owner)))))))))

(defun add-file (project name &key system (template :blank) preview)
  (change project 'add-file preview :name name :system system :template template))

(defclass file-change (system-change)
  ((name :initarg :name :reader change-name)
   (file :reader change-file)))

(defmethod shared-initialize :after ((change file-change) slots &key)
  (declare (ignore slots))
  (with-slots (system name file) change
    (setf file (or (find name (system-files system) :key #'source-file-name :test #'equal)
                   (error "~A has no file named ~A" (system-name system) name)))))

(defun mentions (change)
  (let ((text (system-text (change-system change))))
    (loop for item in (items-of text (source-file-owner (change-file change)))
          for uses = (and (source:form-items item) (list-option text item ":depends-on"))
          append (loop for use in (and uses (items-of text uses))
                       when (equal (change-name change) (source:token text use)) collect (cons uses use)))))

(defun last-first (forms &key (key #'identity))
  (sort (copy-list forms) #'> :key (lambda (item) (source:form-start (funcall key item)))))

(defclass rename-file (file-change) ((new :initarg :new :reader change-new)))

(defmethod shared-initialize :after ((change rename-file) slots &key)
  (declare (ignore slots))
  (with-slots (name new) change
    (let ((slash (position #\/ name :from-end t)))
      (setf new (file-name new))
      (when (and slash (not (find #\/ new))) (setf new (concatenate 'string (subseq name 0 (1+ slash)) new))))))

(defmethod change-label ((change rename-file)) (format nil "Rename ~A to ~A" (change-name change) (change-new change)))

(defmethod reference-after ((change rename-file) reference backward)
  (let* ((project (change-project change)) (old (first (find nil (change-files change) :key #'third))) (new (first (find nil (change-files change) :key #'second))))
    (if (and old new (d:reference-document reference)
             (uiop:pathname-equal (if backward new old) (merge-pathnames (d:reference-document reference) (project-directory project))))
        (renamed-reference reference :document (project-path project (if backward old new)))
        reference)))
(defmethod definition-after ((change rename-file))
  (let* ((text (system-text (change-system change))) (form (source-file-form (change-file change))))
    (when (source:option text (items-of text form) ":pathname")
      (error "~A has its own :pathname. Edit the .asd as code." (change-name change)))
    (dolist (form (last-first (cons (second (items-of text form)) (mapcar #'cdr (mentions change)))) text)
      (setf text (source:replace-form text form (format nil "~S" (change-new change)))))))

(defmethod other-files ((change rename-file))
  (let* ((old (source-file-path (change-file change)))
         (new (make-pathname :name (car (last (uiop:split-string (change-new change) :separator "/"))) :defaults old))
         (contents (or (read-text old) (error "~A is missing" old))))
    (when (uiop:file-exists-p new) (error "~A exists" new))
    (list (list old contents nil) (list new nil contents))))

(defun rename-file (project name new &key system preview)
  (change project 'rename-file preview :name name :new new :system system))

(defclass remove-file (file-change) ())

(defmethod change-label ((change remove-file)) (format nil "Remove ~A" (change-name change)))

(defmethod definition-after ((change remove-file))
  (let ((text (system-text (change-system change))) (file (change-file change)))
    (loop for (list . item) in (last-first (acons (source-file-owner file) (source-file-form file) (mentions change))
                                           :key #'cdr)
          do (setf text (source:remove-item text (source:same-form text list) (source:same-form text item))))
    text))

(defun remove-file (project name &key system preview)
  (change project 'remove-file preview :name name :system system))

(defclass dependency-change (system-change) ((name :initarg :name :reader change-name)))
(defclass add-dependency (dependency-change) ())
(defclass remove-dependency (dependency-change) ())

(defmethod change-label ((change add-dependency)) (format nil "Use ~A" (change-name change)))
(defmethod change-label ((change remove-dependency)) (format nil "Stop using ~A" (change-name change)))

(defmethod definition-after ((change add-dependency))
  (with-slots (system name) change
    (when (member name (system-depends-on system) :test #'string-equal)
      (error "~A already uses ~A" (system-name system) name))
    (add-item system ":depends-on" (format nil "~S" (string-downcase name)))))

(defmethod definition-after ((change remove-dependency))
  (with-slots (system name) change
    (let* ((text (system-text system)) (uses (list-option text (system-form system) ":depends-on"))
           (item (find-if (lambda (form) (equalp name (read-dependency (kind-of text form) text form)))
                          (and uses (items-of text uses)))))
      (unless item (error "~A does not list ~A" (system-name system) name))
      (source:remove-item text uses item))))

(defun add-dependency (project name &key system preview)
  (change project 'add-dependency preview :name (string name) :system system))
(defun remove-dependency (project name &key system preview)
  (change project 'remove-dependency preview :name (string name) :system system))

(defclass set-entry-point (system-change) ((function :initarg :function)))

(defgeneric function-text (function)
  (:method ((name string)) name)
  (:method ((name symbol))
    (let ((*package* (find-package :keyword)) (*print-case* :downcase)) (prin1-to-string name))))

(defmethod change-label ((change set-entry-point)) "Set the entry point")
(defmethod definition-after ((change set-entry-point))
  (with-slots (system function) change
    (let* ((text (system-text system)) (value (format nil "~S" (function-text function)))
           (old (source:option text (items-of text (system-form system)) ":entry-point")))
      (if old (source:replace-form text old value) (add-option system ":entry-point" value)))))

(defun set-entry-point (project function &key system preview)
  (change project 'set-entry-point preview :function function :system system))

(defclass add-system (system-change)
  ((name :initarg :name) (template :initarg :template)))

(defun added-name (change)
  (format nil "~A/~A" (project-name (change-project change)) (check-name (slot-value change 'name))))
(defun added-directory (change)
  (uiop:subpathname (project-directory (change-project change)) (slot-value change 'name) :type :directory))

(defmethod change-label ((change add-system)) (format nil "Add ~A" (added-name change)))

(defmethod definition-after ((change add-system))
  (with-slots (project system name template) change
    (when (find (added-name change) (systems project) :key #'system-name :test #'equal)
      (error "~A exists" (added-name change)))
    (when (uiop:directory-exists-p (added-directory change)) (error "~A exists" (added-directory change)))
    (format nil "~A~%~%~A" (string-right-trim '(#\Newline #\Space) (system-text system))
            (system-definition (template template) (added-name change) name
                               :directory (format nil "~A/" name) :uses (list (system-name system))))))

(defmethod other-files ((change add-system))
  (with-slots (name template) change
    (loop for (file . text) in (starting-files (template template) (added-name change) name)
          collect (list (merge-pathnames file (added-directory change)) nil text))))

(defun add-system (project name &key (template :window) preview)
  (change project 'add-system preview :name name :template template))
