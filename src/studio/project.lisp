(defpackage #:lisp-graphics/studio
  (:use #:cl)
  (:shadow #:rename-file #:export)
  (:local-nicknames (#:source #:lisp-graphics/source) (#:files #:lisp-graphics/files)
                    (#:app #:lisp-graphics/app) (#:rt #:lisp-graphics/app/runtime)
                    (#:b #:lisp-graphics/builder) (#:ui #:lisp-graphics/ui) (#:ed #:lisp-graphics/editor) (#:impl #:lisp-graphics/implementation) (#:introspection #:lisp-graphics/introspection)
                    (#:gray #:trivial-gray-streams) (#:resource #:lisp-graphics/resource) (#:provider #:lisp-graphics/provider) (#:shape #:lisp-graphics/studio/shape)
                    (#:a #:lisp-graphics/ui/runtime) (#:shown #:lisp-graphics/ui/presentation)
                    (#:d #:lisp-graphics/studio/documents) (#:draft #:lisp-graphics/studio/core))
  (:export #:start #:active-buffer #:project #:open-project #:new-project #:project-name #:project-directory #:project-file
           #:available-systems #:system-file #:systems #:system #:system-name #:system-files #:system-depends-on
           #:system-entry-point #:dependency-directories
           #:component #:read-component #:component-type
           #:source-file #:source-file-name #:source-file-path #:project-files #:project-package
           #:asset-edit #:asset-conflict #:conflicting-values #:proposed-asset-edit #:patched #:data-changes #:changes-label #:item #:item-kind #:item-id #:item-data #:item-value #:item-title #:item-properties #:project-path
           #:change #:change-label #:change-files #:changes #:apply-change #:write-change
           #:system-change #:definition-after #:other-files
           #:can-undo-p #:can-redo-p #:undo #:redo
           #:add-file #:rename-file #:remove-file #:add-dependency #:remove-dependency
           #:set-entry-point #:add-system #:save-file #:add-handler #:bind-input
           #:template #:templates #:register-template #:template-title #:template-uses #:starting-files #:file-text
           #:run #:test #:load-project #:open-view #:close-view #:stop #:wait
           #:program #:entry-run #:window-run #:test-run #:load-run #:install-changes #:consequence #:consequence-name #:needs-restart #:needs-recompile #:settle #:execute #:start-program
           #:program-status #:program-output #:program-problem #:program-hosts
           #:program-label #:program-places #:program-system #:program-backtrace #:program-frames #:program-restarts #:choose-restart
           #:frame-label #:frame-places #:frame-variables #:with-program #:host-title #:drive-host
           #:windows #:window-class #:window-package #:window-path #:definition-place #:window-links #:handler-place
           #:buffer #:project-listener #:unsaved-files #:form-before #:form-after #:selected-definition #:close-buffer #:reload-files #:merge-text #:name-at #:package-at #:find-name
           #:indentation #:indent-lines #:completions #:operator-at #:call-text
           #:match #:match-path #:match-start #:match-end #:match-line #:match-text
           #:uses #:search-project #:find-definitions #:rename-definition
           #:watch-value #:profile-program #:inspect-window #:window-inspection #:display-value #:live-fields #:live-property #:live-value #:original-value #:temporary-p #:set-value #:keep #:live-source #:live-identity
           #:properties #:check-value #:lisp-file #:text-change #:open-document #:current-text #:attach-document #:read-document #:edit-operation
           #:propose #:group #:preview #:cancel #:commit #:save #:select #:selection #:project-carried #:edit #:edit-group #:draft-change #:change-paths #:project-past #:project-future
           #:project-saving #:project-preview #:pending-save #:recover #:checkpoint #:restore-work #:unsaved-work #:project-undecided #:decide-work
           #:edit-conflict #:conflict-path #:conflict-overlaps #:overlap-line #:overlap-base #:overlap-mine #:overlap-theirs
           #:project-resources #:computed-resource-uses #:review-import #:resource-uses #:resource-name #:resource-file #:resource-from #:resource-path #:resource-form #:rename-resource #:extract-drawing #:import-resource #:load-resources
           #:evaluation #:evaluation-values #:evaluation-package #:evaluation-text
           #:value-text #:value-type #:parts #:remote-value #:process-run #:process-class #:run-image #:image-running-p #:install-in #:restart-title #:restart-kind
           #:lisp-command #:fresh-lisp #:run-to-end
           #:pick #:window-of #:connect #:project-providers #:export #:release #:build #:start-build #:build-class #:build-command #:entry-point #:build-name #:build-folder #:build-log #:built-file #:export-name
           #:install-extension #:load-extension #:unload-extension #:extension-system #:extension-help
           #:register-help #:on-unload #:extension-callback #:with-extension
           #:panel #:register-panel #:unregister #:panels #:panel-title #:panel-factory #:panel-kinds #:panel-dock))
(in-package #:lisp-graphics/studio)

(defclass project ()
  ((name :initarg :name :reader project-name)
   (file :initarg :file :reader project-file)
   (extension :initform nil :accessor project-extension)
   (extension-listener :initform nil :accessor extension-listener)
   (buffers :initform (make-hash-table :test 'equal) :reader project-buffers)
   (documents :initform (make-hash-table :test 'equal) :reader project-documents)
   (runs :initform nil :accessor project-runs)
   (saving :initarg :saving :initform :each-change :accessor project-saving)
   (undecided :initform nil :accessor project-undecided)
   (preview :initform nil :accessor project-preview)
   (selection :initform nil :accessor project-selection)
   (carried :initform nil :accessor project-carried)
   (providers :initform nil :accessor project-providers)
   (listener :initform nil :accessor project-listener)
   (past :initform nil :accessor project-past)
   (future :initform nil :accessor project-future)))

(defclass system ()
  ((project :initarg :project :reader system-project)
   (name :initarg :name :reader system-name)
   (text :initarg :text :reader system-text)
   (form :initarg :form :reader system-form)
   (files :initform nil :reader system-files)
   (depends-on :initform nil :reader system-depends-on)
   (entry-point :initform nil :reader system-entry-point)))

(defclass source-file ()
  ((name :initarg :name :reader source-file-name)
   (path :initarg :path :reader source-file-path)
   (form :initarg :form :reader source-file-form)
   (owner :initarg :owner :reader source-file-owner)))

(defmethod print-object ((project project) stream)
  (print-unreadable-object (project stream :type t)
    (format stream "~A ~A" (project-name project) (project-file project))))
(defmethod print-object ((system system) stream)
  (print-unreadable-object (system stream :type t) (write-string (system-name system) stream)))
(defmethod print-object ((file source-file) stream)
  (print-unreadable-object (file stream :type t) (write-string (source-file-name file) stream)))

(defgeneric project-directory (project)
  (:method ((project project)) (uiop:pathname-directory-pathname (project-file project))))

(defun read-text (path)
  (when (uiop:file-exists-p path) (uiop:read-file-string path :external-format :utf-8)))

(defun write-text (path text)
  (let ((path (ensure-directories-exist path)))
    (files:replace-file path (if (stringp text) (files:octets text) text)
                        :mode (if (uiop:file-exists-p path)
                                  (files:mode path) #o644))))

(defun same-content-p (a b)
  (if (and (typep a '(vector (unsigned-byte 8))) (typep b '(vector (unsigned-byte 8)))) (equalp a b) (equal a b)))
(defun content-on-disk-p (path expected)
  (cond ((null expected) (not (probe-file path)))
        ((stringp expected) (equal expected (read-text path)))
        (t (and (uiop:file-exists-p path) (same-content-p expected (alexandria:read-file-into-byte-vector path))))))

(defun definition-text (project)
  (or (read-text (project-file project)) (error "~A is gone" (project-file project))))

(defun check-name (name)
  (let ((name (string-downcase name)))
    (unless (and (<= 1 (length name) 80) (alpha-char-p (char name 0))
                 (every (lambda (c) (or (alphanumericp c) (find c "-_.+"))) name)
                 (char/= #\. (char name (1- (length name)))))
      (error "~S cannot name a system. Use letters, digits and - _ . +" name))
    name))

(defun available-systems ()
  (asdf:ensure-source-registry)
  (let ((found (make-hash-table :test #'equal)))
    (maphash (lambda (name path) (setf (gethash name found) path)) asdf/source-registry:*source-registry*)
    (dolist (name (asdf:registered-systems))
      (let ((path (asdf:system-source-file (asdf:registered-system name))))
        (when (and path (equal name (asdf:primary-system-name name)))
          (setf (gethash name found) path))))
    (sort (loop for name being the hash-keys of found using (hash-value path) collect (cons name path))
          #'string< :key #'car)))

(defgeneric system-file (designator)
  (:method ((name string))
    (asdf/session:with-asdf-session ()
      (let* ((primary (asdf:primary-system-name name)) (known (asdf:registered-system primary)))
        (or (and known (asdf:system-source-file known))
            (system-file (asdf/system-registry:search-for-system-definition primary))))))
  (:method ((system asdf:system)) (asdf:system-source-file system))
  (:method ((path pathname)) path)
  (:method ((missing null)) nil))

(defun native-path (text)
  (if (uiop:string-prefix-p "~/" text)
      (merge-pathnames (uiop:parse-native-namestring (subseq text 2)) (user-homedir-pathname))
      (uiop:parse-native-namestring text)))

(defun path-text-p (text)
  (or (find (char text 0) "./~") (uiop:string-suffix-p text "/")
      (member (pathname-type text) '("asd" "lisp") :test #'equal)))

(defun definition-in (directory)
  (let ((files (uiop:directory-files directory "*.asd")))
    (cond ((find (car (last (pathname-directory directory))) files :key #'pathname-name :test #'equal))
          ((cdr files) (error "~A has several systems. Open one of~{ ~A~}" directory (mapcar #'file-namestring files)))
          (t (first files)))))

(defun definition-above (path)
  (loop for dir = (uiop:pathname-directory-pathname path) then above
        for above = (uiop:pathname-parent-directory-pathname dir)
        thereis (definition-in dir) until (equal dir above)))

(defgeneric open-project (designator)
  (:method ((name symbol)) (open-project (string-downcase name)))
  (:method ((text string))
    (if (path-text-p text) (open-project (native-path text))
        (open-project (or (system-file text) (error "ASDF cannot find a system named ~A" text)))))
  (:method ((path pathname))
    (let* ((path (merge-pathnames path (uiop:getcwd))) (directory (uiop:ensure-directory-pathname path))
           (file (cond ((uiop:directory-exists-p directory) (definition-in directory))
                       ((not (uiop:file-exists-p path)) (error "No file at ~A" path))
                       ((equal "asd" (pathname-type path)) path)
                       (t (definition-above (truename path))))))
      (unless file (error "~A does not belong to a system" path))
      (source:read-tree (read-text file))
      (make-instance 'project :name (pathname-name file) :file (truename file)))))

(defun relative (text form default)
  (if form (source:contents text (if (source:form-items form) (first (source:form-items form)) form)) default))

(defun items-of (text form) (source:active-items text (source:form-items form)))

(defun list-option (text form key)
  (let ((option (source:option text (items-of text form) key)))
    (when (typep option 'source:list-form) option)))

(defgeneric component-type (kind)
  (:method (kind) (when (search "CL-SOURCE-FILE" (string kind)) "lisp"))
  (:method ((kind (eql :file))) "lisp")
  (:method ((kind (eql :clog-file))) "clog"))

(defgeneric read-component (kind text form owner base)
  (:method (kind text form owner base)
    (let* ((name (source:token text (second (items-of text form))))
           (path (relative text (source:option text (items-of text form) ":pathname") name)))
      (when path
        (list (make-instance 'source-file :name name :form form :owner owner
                                          :path (uiop:subpathname base path :type (component-type kind)))))))
  (:method ((kind (eql :module)) text form owner base)
    (let ((name (source:token text (second (items-of text form))))
          (components (list-option text form ":components")))
      (when components
        (read-components text components
                         (uiop:subpathname base (relative text (source:option text (items-of text form) ":pathname") name)
                                           :type :directory))))))

(defun kind-of (text form)
  (let ((head (source:head text form))) (when head (intern (string-upcase head) :keyword))))

(defun read-components (text list base)
  (loop for form in (items-of text list) for kind = (kind-of text form)
        when kind append (read-component kind text form list base)))

(defgeneric read-dependency (kind text form)
  (:method (kind text form) (source:token text form))
  (:method ((kind (eql :version)) text form) (source:token text (second (source:form-items form))))
  (:method ((kind (eql :require)) text form) (source:token text (second (source:form-items form))))
  (:method ((kind (eql :feature)) text form)
    (let ((dependency (third (source:form-items form))))
      (when dependency (read-dependency (kind-of text dependency) text dependency)))))

(defmethod initialize-instance :after ((system system) &key)
  (with-slots (project text form files depends-on entry-point) system
    (let* ((options (items-of text form)) (entry (source:option text options ":entry-point"))
           (components (list-option text form ":components")) (uses (list-option text form ":depends-on")))
      (when components (setf files (read-components text components (system-directory system))))
      (when uses
        (setf depends-on (loop for item in (items-of text uses)
                               for name = (read-dependency (kind-of text item) text item) when name collect name)))
      (when entry (setf entry-point (or (source:contents text entry) (source:form-text text entry)))))))

(defun system-directory (system)
  (let ((text (system-text system)))
    (uiop:subpathname (project-directory (system-project system))
                      (or (relative text (source:option text (items-of text (system-form system)) ":pathname") "") "")
                      :type :directory)))

(defun system-serial-p (system)
  (let* ((text (system-text system)) (serial (source:option text (items-of text (system-form system)) ":serial")))
    (and serial (not (equal "nil" (source:token text serial))))))

(defun systems (project &optional (text (definition-text project)))
  (loop for form in (source:active-items text (source:read-tree text))
        when (equal "defsystem" (source:head text form))
          collect (make-instance 'system :project project :text text :form form
                                         :name (source:token text (second (items-of text form))))))

(defun system (project &optional name (text (definition-text project)))
  (let ((all (systems project text)))
    (cond ((find (or name (project-name project)) all :key #'system-name :test #'equal))
          (name (error "~A has no system named ~A" (file-namestring (project-file project)) name))
          ((first all))
          (t (error "~A defines no systems" (project-file project))))))

(defun project-files (project)
  (remove-duplicates (mapcan (lambda (system) (copy-list (system-files system))) (systems project))
                     :key #'source-file-path :test #'uiop:pathname-equal :from-end t))

(defun lisp-files (project)
  (remove "lisp" (project-files project) :key (lambda (file) (pathname-type (source-file-path file))) :test-not #'equal))

(defun project-texts (project)
  (loop for file in (lisp-files project) for text = (read-text (source-file-path file))
        when text collect (cons (source-file-path file) text)))

(defun project-package (project &optional (name (system-name (system project))))
  (let ((packages (loop for file in (append (system-files (system project name)) (lisp-files project))
                        for text = (and (equal "lisp" (pathname-type (source-file-path file)))
                                        (read-text (source-file-path file)))
                        append (loop for d in (and text (source:definitions text))
                                     when (member (source:definition-operator d) '("defpackage" "define-package")
                                                  :test #'equal)
                                       collect (cons (source:definition-name d) file)))))
    (destructuring-bind (&optional package . file) (or (assoc name packages :test #'equal) (first packages))
      (values package file))))

(defun dependency-directories (project &optional (name (system-name (system project))))
  (let ((seen nil) (directories (list (project-directory project))))
    (labels ((visit (project name)
               (dolist (dependency (system-depends-on (system project name)))
                 (unless (member dependency seen :test #'equal)
                   (push dependency seen)
                   (let ((next (ignore-errors (open-project (system-file dependency)))))
                     (when next
                       (pushnew (project-directory next) directories :test #'uiop:pathname-equal)
                       (ignore-errors (visit next dependency))))))))
      (visit project name))
    (nreverse directories)))
