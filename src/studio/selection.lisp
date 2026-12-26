(in-package #:lisp-graphics/studio)

(defgeneric select (project &rest references)
  (:method ((project project) &rest references) (setf (project-selection project) (remove nil references)) (selection project)))
(defgeneric selection (project)
  (:method ((project project)) (values (first (project-selection project)) (project-selection project))))

(defun carry-selection (project change backward)
  (let* ((old (project-selection project)) (new (mapcar (lambda (reference) (reference-after change reference backward)) old)))
    (unless (every #'eq old new) (setf (project-selection project) new (project-carried project) new))))
(defun renamed-reference (reference &key (document (d:reference-document reference)) (id (d:reference-id reference)) (within (d:reference-within reference)))
  (d:reference document (d:reference-kind reference) id :within within :image (d:reference-image reference)))

(defgeneric window-of (project class)
  (:method ((project project) (class class)) (window-of project (class-name class)))
  (:method ((project project) (name symbol))
    (find-if (lambda (window) (and (string-equal (window-class window) name) (symbol-package name)
                                   (string-equal (window-package window) (package-name (symbol-package name)))))
             (windows project))))

(defvar *shown* (make-hash-table :test 'eq #+sbcl :weakness #+sbcl :key #+sbcl :synchronized #+sbcl t))
(defgeneric show-in (project host)
  (:method (project host) (when project (setf (gethash host *shown*) project)) host))

(defun project-path (project path) (enough-namestring path (project-directory project)))

(defgeneric controls-at (project component host place x y)
  (:method ((project project) component host place x y)
    (let ((window (window-of project (class-of component))) (found nil))
      (when window
        (let ((design (b:read-design (current-text project (window-path window)) (window-class window))) (marks (make-hash-table :test 'eq))
              (document (project-path project (window-path window))))
          (b:with-marks (marks)
            (shown:walk-tree host (b:draw-view design component) place
                          (lambda (entry)
                            (when (a::over-p entry x y)
                              (let ((control (b:control-of design marks (a:entry-node entry))) (inner (a::region-owner (a:entry-node entry))))
                                (when control
                                  (pushnew (d:reference document :control (b:control-key control) :within (window-class window)) found :key #'d:reference-id :test #'equal))
                                (when inner (setf found (append (controls-at project inner host (a::entry-rect entry) x y) found))))))))))
      found)))

(defgeneric pick (view x y)
  (:method (view x y)
    (let* ((project (or (gethash view *shown*) (error "~A does not show a project" view)))
           (found (controls-at project (a:app-scene view) view (list 0 0 (a:app-width view) (a:app-height view)) x y)))
      (values (first found) found))))
