(in-package #:lisp-graphics/studio)

(defvar *installing-tools* nil)

(defun extension-system (project)
  "Return the active companion system name for PROJECT, or NIL."
  (when (project-extension project) (installed-system (project-extension project))))

(defun extension-help (project)
  "Return PROJECT's private task catalog, or NIL. Pass it as :CATALOG to help queries."
  (when (project-extension project) (installed-help (project-extension project))))

(defun staging ()
  (or *installing-tools* (error "Use inside a Studio extension installer.")))

(defun register-help (catalog)
  "Publish CATALOG to the project's help search when the current installer succeeds."
  (check-type catalog lisp-graphics/help::catalog)
  (when (installed-help (staging)) (error "A companion provides one help catalog."))
  (setf (installed-help (staging)) catalog))

(defun on-unload (function)
  "During installation, schedule a zero-argument FUNCTION to release a subscription or cancel a job.
Cleanup runs in reverse order on failure, reload or unload."
  (check-type function function)
  (push function (installed-cleanup (staging)))
  function)

(defun extension-callback (project function)
  "Wrap FUNCTION during installation. Late calls after unload or replacement return NIL.
Invoke the result on the editor thread for changes to the project."
  (check-type function function)
  (let ((tools (staging)))
    (lambda (&rest arguments)
      (when (eq tools (project-extension project)) (apply function arguments)))))

(defmacro with-extension ((project) &body body)
  "Resolve draft operations in PROJECT and the built-in registry for BODY on this thread.
Pass NIL for built-ins alone. Studio's project edit methods supply this binding automatically."
  (let ((owner (gensym)))
    `(let* ((,owner ,project)
            (lisp-graphics/studio/registry::*local-operations*
              (when (and ,owner (project-extension ,owner)) (installed-operations (project-extension ,owner)))))
       ,@body)))

(defun release-tools (tools)
  (when tools
    (loop while (installed-cleanup tools)
          do (handler-case (funcall (pop (installed-cleanup tools)))
               (error (e) (warn "Extension cleanup failed. ~A" e))))))

(defun replace-tools (project next)
  (let ((old (shiftf (project-extension project) next)))
    (when (and (typep (project-preview project) 'edit) (edit-generation (project-preview project)))
      (setf (project-preview project) nil))
    (unwind-protect
         (when (extension-listener project)
           (funcall (extension-listener project) (when old (installed-panels old))))
      (release-tools old))))

(defun unload-extension (project)
  "Remove PROJECT's panels, operations and help and run cleanup once. Lisp definitions stay loaded."
  (when *installing-tools* (error "Cannot unload during installation."))
  (when (project-extension project)
    (replace-tools project nil)
    t))

(defun install-extension (project system installer)
  "Call INSTALLER with PROJECT on the editor thread. Register panels, draft operations,
help and cleanup inside INSTALLER. A successful return replaces the previous companion.
On failure the old registrations stay active. Lisp definitions and arbitrary I/O cannot be rolled back."
  (when *installing-tools* (error "Cannot nest extension installations."))
  (check-type system string)
  (let ((next (make-extension :system system :operations (make-hash-table :test 'equal))) (ready nil))
    (unwind-protect
         (let ((*installing-tools* next)
               (*reserved-titles* (make-hash-table :test 'equalp))
               (lisp-graphics/studio/registry::*local-operations* (installed-operations next))
               (lisp-graphics/studio/registry::*installing* (installed-operations next)))
           (dolist (panel *panels*) (setf (gethash (panel-title panel) *reserved-titles*) t))
           (let ((*panels* nil))
             (funcall installer project)
             (setf (installed-panels next) *panels* ready t)))
      (unless ready (release-tools next)))
    (replace-tools project next)
    system))

(defun load-extension (project &key system)
  "Load or reload a trusted companion SYSTEM in PROJECT's ASDF file, defaulting to NAME/studio.
Its same-named package must export INSTALL accepting PROJECT. This executes arbitrary Lisp."
  (let ((name (or system (format nil "~A/studio" (project-name project)))))
    (system project name)
    (install-extension project name
      (lambda (project)
        (load-definition project)
        (asdf:load-system name :force t)
        (let ((package (or (find-package (string-upcase name)) (error "~A needs a package named ~A." name name))))
          (multiple-value-bind (entry status) (find-symbol "INSTALL" package)
            (unless (and (eq status :external) (fboundp entry))
              (error "~A must export INSTALL." name))
            (funcall entry project)))))))

(defmethod initialize-instance :after ((change edit) &key)
  (let ((tools (project-extension (change-project change))))
    (when (and tools (gethash (edit-operation-name change) (installed-operations tools)))
      (setf (edit-generation change) (installed-generation tools)))))

(defun check-extension-edit (project change)
  (when (typep change 'edit)
    (unless (eq project (change-project change)) (error "That edit belongs to another project."))
    (let ((tools (project-extension project)))
      (when (and (edit-generation change) (not (eq (edit-generation change) (and tools (installed-generation tools)))))
        (error "The extension changed. Propose the edit again.")))))

(defmethod propose :around ((project project) operation &key &allow-other-keys)
  (declare (ignore operation))
  (with-extension (project) (call-next-method)))
(defmethod preview :around ((project project) change &key &allow-other-keys)
  (check-extension-edit project change)
  (with-extension (project) (call-next-method)))
(defmethod write-change :around ((project project) (change edit))
  (check-extension-edit project change)
  (with-extension (project) (call-next-method)))
(defmethod changes :around ((change edit))
  (with-extension ((change-project change)) (call-next-method)))
