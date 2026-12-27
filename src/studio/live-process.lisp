(in-package #:lisp-graphics/studio)

(defclass process-field (live-field)
  ((package :initarg :package :reader field-package)
   (class :initarg :class :reader field-class)
   (shown :initarg :shown :accessor display-value)))

(defmethod live-identity ((field process-field))
  (list (field-package field) (field-class field) (field-key field)))

(defmethod sources-of ((field process-field) definitions)
  (if (field-class field)
      (slot-sources definitions (field-class field) (field-key field) (field-package field))
      (variable-sources definitions (field-key field) (field-package field))))

(defun check-process-run (program)
  (unless (and (eq :running (program-status program)) (image-running-p (run-image program)))
    (error "The selected process is no longer running. Select it again.")))

(defun field-request (field action &rest arguments)
  (let ((program (field-program field)))
    (check-process-run program)
    (first (apply #'ask (run-image program) :live-field (run-id program) (field-object field) action arguments))))

(defmethod live-value ((field process-field))
  (setf (display-value field) (field-request field :read)))

(defmethod set-value ((project project) (field process-field) value &key (expected (live-value field)))
  (unless (eq project (program-project (field-program field))) (error "This field belongs to another project."))
  (let ((new (field-request field :write expected value)))
    (unless (temporary-p field) (setf (original-value field) expected))
    (setf (display-value field) new
          (field-adjustment field) (unless (equal new (original-value field)) (list new)))
    new))

(defun field-description-on-wire (program field)
  (let* ((handles (child-handles program))
         (index (or (position field handles) (vector-push-extend field handles)))
         (key (field-key field)) (class (unless (typep field 'live-variable) (class-name (class-of (field-object field)))))
         (description (copy-list (live-property field))) (type (getf description :type)))
    (setf (getf description :name) (symbol-name key))
    (unless (every (lambda (part) (or (numberp part) (keywordp part) (and (symbolp part) (eq (symbol-package part) (find-package :cl)))))
                   (uiop:ensure-list type))
      (setf (getf description :type) t))
    (list index (package-name (symbol-package (or class key))) (when class (symbol-name class)) description (live-value field))))

(defun read-process-field (program description definitions)
  (destructuring-bind (index package class property value) description
    (let ((known (find index (program-fields program) :key #'field-object)))
      (if known
          (progn
            (setf (display-value known) value)
            (unless (temporary-p known)
              (setf (original-value known) value (field-adjustment known) nil
                    (field-source known) (sources-of known definitions)))
            known)
          (let ((field (make-instance 'process-field :program program :host (run-image program) :object index
                                      :package package :class class :key (getf property :name) :property property
                                      :original value :shown value)))
            (setf (field-source field) (sources-of field definitions))
            (push field (program-fields program))
            field)))))

(defun on-window-thread (server run function)
  (let* ((program (program-of server run)) (root (server-root server))
         (host (when root (lisp-graphics/core:context root)))
         (done (impl:make-semaphore :name "window answer")) (lock (impl:make-mutex :name "window edit"))
         (pending t) (result nil) (problem nil))
    (unless (and program (eq program (server-program server)) (eq :running (program-status program)) host)
      (error "The project window is not running."))
    (app:post host
      (lambda ()
        (impl:with-mutex (lock)
          (when pending
            (handler-case
                (progn
                  (unless (eq root (server-root server)) (error "That window has closed."))
                  (setf (program-hosts program) (list host)
                        result (funcall function program host)))
              (error (e) (setf problem e)))
            (setf pending nil)
            (impl:signal-semaphore done)))))
    (unless (impl:wait-on-semaphore done :timeout 2)
      (impl:with-mutex (lock) (when pending (setf pending nil) (error "The project window did not respond."))))
    (when problem (error problem))
    result))

(defmethod answer ((server server) (verb (eql :live-field)) arguments)
  (destructuring-bind (run index action &optional expected value) arguments
    (on-window-thread server run
      (lambda (program host)
        (let ((field (aref (child-handles program) index)))
          (unless (eq host (field-host field)) (error "The selected window has closed."))
          (ecase action
            (:read (live-value field))
            (:write (adjust-field field expected value))))))))

(defun wire-reference (reference)
  (when reference
    (list (namestring (d:reference-document reference)) (d:reference-kind reference)
          (d:reference-id reference) (d:reference-within reference) (d:reference-image reference))))

(defun read-wire-reference (project value)
  (when value
    (destructuring-bind (file kind id within image) value
      (unless (find file (lisp-files project)
                    :key (lambda (source) (project-path project (source-file-path source))) :test #'equal)
        (error "Unknown source file ~A" file))
      (d:reference file kind id :within within :image image))))

(defun window-layout (host)
  (list (a:app-width host) (a:app-height host)
        (loop for entry in (reverse (a:app-controls host))
              for id = (a:id entry)
              when (and id (or (stringp id) (integerp id) (keywordp id)))
                collect (list id (a:role entry) (a:bounds entry)))))

(defun window-snapshot (program host x y)
  (let ((root (app:root host)))
    (multiple-value-bind (id owner)
        (when (and x y (typep root 'ui:component)) (ui:control-at host x y))
      (multiple-value-bind (ref all bounds asset picture key)
          (when (and x y (typep root 'ui:component)) (pick host x y))
        (declare (ignore all))
        (when (and (child-editing program) (typep root 'ui:component))
          (ui:highlight host (cond (key (lambda () (tracked-bounds host key)))
                                   (id (lambda () (ui:bounds host id))))))
        (let ((object (or owner root)))
          (list (child-editing program) id (send-value (child-server program) object)
                (wire-reference ref) (or picture bounds) (wire-reference asset)
                (loop for field in (live-fields program host object)
                      collect (field-description-on-wire program field))
                (when (typep root 'ui:component) (window-layout host))))))))

(defun window-input (program host event)
  (case (first event)
    (:down
     (handler-case
         (send (child-server program) (child-id program) :picked
               (window-snapshot program host (second event) (third event)))
       (error (e) (format (program-console program) "~&Cannot inspect the selection. ~A~%" e))))
    (:key
     (when (eql 41 (second event))
       (edit-window program host nil)
       (send (child-server program) (child-id program) :picked (window-snapshot program host nil nil)))))
  t)

(defun edit-window (program host editing)
  (unless (eq (child-editing program) editing)
    (if editing
        (progn
          (app:release-input host)
          (when (typep (app:root host) 'ui:component) (setf (previous-highlight program) (ui:highlight host nil)))
          (setf (previous-filter program) (app:input-filter host)
                (app:input-filter host) (lambda (event) (window-input program host event))))
        (progn
          (when (typep (app:root host) 'ui:component) (ui:highlight host (previous-highlight program)))
          (setf (app:input-filter host) (previous-filter program))))
    (setf (child-editing program) editing)))

(defmethod answer ((server server) (verb (eql :inspect-window)) arguments)
  (destructuring-bind (run editing x y id) arguments
    (on-window-thread server run
      (lambda (program host)
        (show-in (program-project program) host)
        (when id
          (let ((entry (or (a:target host id) (error "~A is no longer visible. Select the window again." id))))
            (multiple-value-setq (x y) (a:center entry))
            (unless (eq entry (a:inspect-at host x y)) (error "~A is covered. Select a visible point in the project window." id))))
        (edit-window program host editing)
        (window-snapshot program host x y)))))

(defmethod answer ((program process-run) (verb (eql :picked)) arguments)
  (impl:with-recursive-lock ((program-lock program)) (setf (incoming-selection program) (first arguments))))

(defun accept-window-selection (program packet)
  (destructuring-bind (editing id object ref box asset fields layout) packet
    (let* ((project (program-project program)) (definitions (live-definitions project)))
      (setf (window-inspection program)
            (list :layout layout :editing editing :id id :object (remote (run-image program) object)
                  :reference (read-wire-reference project ref) :bounds box :asset (read-wire-reference project asset)
                  :fields (loop for field in fields collect (read-process-field program field definitions)))))))

(defgeneric window-inspection (program)
  (:documentation "The latest selection in a separate window, including :OBJECT, :REFERENCE, :ASSET, :BOUNDS, :FIELDS and a :LAYOUT snapshot of visible controls."))
(defmethod window-inspection :before ((program process-run))
  (let ((selection (impl:with-recursive-lock ((program-lock program)) (shiftf (incoming-selection program) nil))))
    (when selection (accept-window-selection program selection))))

(defgeneric inspect-window (program &key edit x y id)
  (:documentation "Inspect a separate process window by visible control ID, at X and Y or at its root. With EDIT, route clicks to WINDOW-INSPECTION until released.")
  (:method ((program process-run) &key edit x y id)
    (check-process-run program)
    (impl:with-recursive-lock ((program-lock program)) (setf (incoming-selection program) nil))
    (accept-window-selection program (first (ask (run-image program) :inspect-window (run-id program) (not (null edit)) x y id)))))
