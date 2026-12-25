(in-package #:lisp-graphics/studio)

(defstruct (window (:constructor %window (class package path)))
  class package path)

(defun text-package (text)
  (let ((form (find "in-package" (source:read-tree text) :key (lambda (f) (source:head text f)) :test #'equal)))
    (when form (source:token text (second (source:form-items form))))))

(defun project-texts (project)
  (loop for file in (lisp-files project) for path = (source-file-path file) for text = (read-text path)
        when text collect (cons path text)))

(defun windows (project)
  (loop for (path . text) in (project-texts project)
        append (handler-case (loop for class in (b:view-classes text)
                                   collect (%window class (text-package text) path))
                 (source:unreadable () nil))))

(defun definition-place (project name)
  (loop for (path . text) in (project-texts project)
        for d = (ignore-errors (source:definition text name))
        when d return (values path (source:definition-start d))))

(defun handler-name (class action)
  (list "handle-action" (list class (list "eql" (string-downcase action)))))

(defun handler-place (project class action) (definition-place project (handler-name class action)))

(defun handler-file (project class)
  (or (loop for (path . text) in (project-texts project)
            when (find-if (lambda (d) (destructuring-bind (name &optional params &rest more) (source:definition-signature d)
                                        (declare (ignore more))
                                        (and (equal "handle-action" name) (consp params) (equal class (first params)))))
                          (ignore-errors (source:definitions text)))
              return path)
      (let ((window (find class (windows project) :key #'window-class :test #'equal)))
        (and window (window-path window)))
      (error "~A has no window named ~A" (project-name project) class)))

(defun add-handler (project class action &key preview)
  (when (handler-place project class action) (error "~A already handles :~A" class action))
  (let* ((path (handler-file project class)) (text (read-text path)))
    (finish project
            (%change (format nil "Handle ~A" action)
                     (list (list path text (format nil "~A~%~%~A" (string-right-trim '(#\Newline #\Space) text)
                                                   (handler-text class action)))))
            preview)))
