(in-package #:lisp-graphics/studio)

(defclass window ()
  ((class :initarg :class :reader window-class)
   (package :initarg :package :reader window-package)
   (path :initarg :path :reader window-path)))

(defmethod print-object ((window window) stream)
  (print-unreadable-object (window stream :type t)
    (format stream "~A:~A" (window-package window) (window-class window))))

(defun text-package (text)
  (let ((form (find "in-package" (source:read-tree text) :key (lambda (form) (source:head text form)) :test #'equal)))
    (when form (source:token text (second (source:form-items form))))))

(defun windows (project)
  (loop for (path . text) in (project-texts project)
        append (handler-case (loop for class in (b:view-classes text)
                                   collect (make-instance 'window :class class :package (text-package text) :path path))
                 (source:unreadable () nil))))

(defun definition-place (project name)
  (loop for (path . text) in (project-texts project)
        for definition = (ignore-errors (source:definition text name))
        when definition return (values path (source:definition-start definition))))

(defun handler-place (project class action)
  (definition-place project `("handle-action" (,class ("eql" ,(string-downcase action))))))

(defun handles-actions-p (text class)
  (find-if (lambda (definition)
             (destructuring-bind (name &optional parameters &rest more) (source:definition-signature definition)
               (declare (ignore more))
               (and (equal "handle-action" name) (consp parameters) (equal class (first parameters)))))
           (ignore-errors (source:definitions text))))

(defclass add-handler (change)
  ((class :initarg :class)
   (action :initarg :action)))

(defmethod change-label ((change add-handler)) (format nil "Handle ~A" (slot-value change 'action)))

(defmethod changes ((change add-handler))
  (with-slots (project class action) change
    (when (handler-place project class action) (error "~A already handles :~A" class action))
    (let* ((texts (project-texts project))
           (window (or (find class (windows project) :key #'window-class :test #'equal)
                       (error "~A has no window named ~A" (project-name project) class)))
           (place (or (find-if (lambda (file) (handles-actions-p (cdr file) class)) texts)
                      (assoc (window-path window) texts :test #'uiop:pathname-equal))))
      (destructuring-bind (path . text) place
        (list (list path text (format nil "~A~%~%~A" (string-right-trim '(#\Newline #\Space) text)
                                      (handler-text class action))))))))

(defun add-handler (project class action &key preview)
  (change project 'add-handler preview :class class :action action))
