(in-package #:lisp-graphics/studio)

(defmethod provider:connect :before ((name (eql :3dpipeline)))
  (unless (member name (provider:providers)) (asdf:load-system "lisp-graphics/studio-pipeline")))
(defgeneric connect (project name)
  (:method ((project project) name)
    (let ((provider (provider:connect name))) (push provider (project-providers project)) provider)))

(defgeneric use-result (subject document result)
  (:method (subject document result) (declare (ignore document result)) (error "~A cannot take what this job made" subject))
  (:method ((node hash-table) document result)
    (let ((asset (draft::field (placed-root node document) "asset")))
      (unless asset (error "~A has no mesh to replace" (draft::field node "name" (draft::field node "id"))))
      (list :set-asset :asset (shape:carry asset result))))
  (:method ((definition source:definition) document (result string)) (declare (ignore document)) (list :replace :text result))
  (:method ((artwork b:artwork) document (result cons)) (declare (ignore document)) (list :replace :data (b:data-text result))))

(defmethod propose ((project project) (operation (eql :use-result)) &key subject job)
  (let ((subject (or subject (selection project) (error "Select something first"))))
    (destructuring-bind (operation &rest inputs) (multiple-value-call #'use-result (found-subject project subject) (provider:result job))
      (apply #'propose project operation :subject subject inputs))))

(defclass build (provider:job)
  ((name :initarg :name :reader build-name) (folder :initarg :folder :reader build-folder))
  (:default-initargs :operation "export"))
(defgeneric build-command (build)
  (:documentation "The program and arguments that make BUILD in a process of their own."))
(defun build-log (build) (merge-pathnames "build.log" (build-folder build)))
(defgeneric built-file (build)
  (:method ((build build)) (merge-pathnames (build-name build) (build-folder build))))

(defgeneric start-build (build)
  (:method ((build build))
    (provider:start-job build
      (lambda (build)
        (let ((process (uiop:launch-program (build-command build) :output (build-log build)
                                                                  :if-output-exists :error :error-output :output)))
          (unwind-protect
               (progn (loop while (uiop:process-alive-p process) do (provider:progress build 0 "Building") (sleep 1/10))
                      (unless (zerop (uiop:wait-process process)) (error "See ~A" (build-log build)))
                      (built-file build))
            (when (uiop:process-alive-p process) (uiop:terminate-process process)) (uiop:wait-process process)))))))

(defun export-name (text)
  (let ((name (string-downcase text)))
    (unless (and (<= 1 (length name) 48) (char<= #\a (char name 0) #\z)
                 (every (lambda (c) (or (char<= #\a c #\z) (char<= #\0 c #\9) (find c "-_"))) name))
      (error "Start with a letter and use up to 48 letters, digits, hyphens or underscores"))
    name))

(defun missing-resources (project)
  (loop for resource in (project-resources project) for from = (first (source:read-tree (resource-from resource) :partial t))
        for path = (when (typep from 'source:string-form) (source:contents (resource-from resource) from))
        when (and path (not (source:option (resource-text resource) (source:form-items (resource-form resource)) ":system"))
                  (not (uiop:file-exists-p (merge-pathnames path (project-directory project)))))
          collect path))

(defgeneric missing (project system)
  (:method ((project project) system)
    (append (loop for file in (system-files system) unless (uiop:file-exists-p (source-file-path file)) collect (project-path project (source-file-path file)))
            (loop for name in (system-depends-on system) unless (or (find name (systems project) :key #'system-name :test #'equal) (ignore-errors (asdf:find-system name nil))) collect name)
            (missing-resources project))))

(defgeneric entry-point (project system)
  (:method ((project project) system)
    (declare (ignore project))
    (or (system-entry-point system) (error "~A has no entry point. Enter the function that starts it first." (system-name system)))))

(defgeneric build-class (backend)
  (:method (backend) (error "Nothing builds a program for ~(~A~) here" backend)))

(defgeneric release (project folder version &key system)
  (:documentation "With lisp-graphics/studio loaded, build a trusted PROJECT in a fresh FOLDER.
Return local archive and checksum paths. This loads SYSTEM and does not publish the files."))

(defgeneric export (project folder &key system backend revision)
  (:method ((project project) folder &key system (backend :sdl) (revision ""))
    (let* ((system (system project system)) (name (export-name (substitute #\- #\/ (system-name system)))) (class (build-class backend))
           (folder (uiop:ensure-directory-pathname folder)) (record (merge-pathnames "system.sexp" folder)) (missing (missing project system)))
      (when missing (error "~A needs ~{~A~^, ~}" (system-name system) missing))
      (when (uiop:file-exists-p record) (error "~A already holds a build" folder))
      (let ((entry (entry-point project system)))
        (with-open-file (out (ensure-directories-exist record) :direction :output :external-format :utf-8)
          (with-standard-io-syntax
            (let ((*print-readably* nil))
              (prin1 (list :file (namestring (project-file project)) :system (system-name system) :entry entry :revision revision
                           :directories (mapcar #'namestring (dependency-directories project (system-name system))))
                     out)))))
      (start-build (make-instance class :name name :folder (truename folder))))))
