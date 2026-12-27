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
    (let ((window (window-of project (class-of component))) (found nil) (box nil))
      (when window
        (let ((design (b:read-design (current-text project (window-path window)) (window-class window))) (marks (make-hash-table :test 'eq))
              (document (project-path project (window-path window))))
          (b:with-marks (marks)
            (shown:walk-tree host (b:draw-view design component) place
                          (lambda (entry)
                            (when (a::over-p entry x y)
                              (let ((control (b:control-of design marks (a:entry-node entry))) (inner (a::region-owner (a:entry-node entry))))
                                (when control
                                  (setf box (copy-list (a:bounds entry)))
                                  (pushnew (d:reference document :control (b:control-key control) :within (window-class window)) found :key #'d:reference-id :test #'equal))
                                (when inner
                                  (multiple-value-bind (children child-box) (controls-at project inner host (a::entry-rect entry) x y)
                                    (when children (setf found (append children found) box child-box)))))))))))
      (values found box))))

(defstruct painted-frame entries pictures)
(defvar *painted-frames* (make-hash-table :test 'eq #+sbcl :weakness #+sbcl :key #+sbcl :synchronized #+sbcl t))
(defvar *picture-host* nil)
(defvar *painting-frame* nil)
(defvar *picture-versions* nil)
(defvar *picture-clips* nil)
(defvar *picture-matrix* nil)

(defmethod a:present :around (backend (host a:application))
  (if (not (gethash host *shown*)) (call-next-method)
      (let ((*picture-host* host) (*painting-frame* (make-painted-frame)) (*picture-clips* nil) (*picture-matrix* nil)
            (*picture-versions* (make-hash-table)))
        (multiple-value-prog1 (call-next-method)
          (setf (gethash host *painted-frames*) *painting-frame*)))))

(defun painted-frame-of (host)
  (if (eq *picture-host* host) *painting-frame* (gethash host *painted-frames*)))

(defmethod lisp-graphics/ui/layout:paint :before (node backend placed bounds)
  (declare (ignore node backend bounds))
  (when (and *picture-host* shown:*painting* (eq placed (a:entry-placed shown:*painting*)))
    (push shown:*painting* (painted-frame-entries *painting-frame*))))

(defun widget-path (node)
  "Name a passive widget by its position below the nearest named ancestor."
  (loop for child = node then parent
        for parent in (append (lisp-graphics/ui/style:ancestors-of node) '(nil))
        for id = (lisp-graphics/ui/widget:widget-id child)
        collect (or id (list (lisp-graphics/ui/widget:node-tag child)
                             (and parent (position child (lisp-graphics/ui/widget:node-children parent)))))
        until id))

(defun entry-key (entry)
  (when entry (list (a:entry-scene entry) (widget-path (a:entry-node entry)))))

(defun tracked-bounds (host key)
  "Where KEY from PICK is on the displayed frame. A hidden widget has no outline."
  (let ((frame (painted-frame-of host)))
    (when (and frame key (not (ui:dialog-open-p host)))
      (destructuring-bind (owner path &optional source index part) key
        (let ((entry (find-if (lambda (item)
                                (and (eq owner (a:entry-scene item)) (equal path (widget-path (a:entry-node item)))))
                              (painted-frame-entries frame))))
          (when entry
            (if source
                (loop for picture in (painted-frame-pictures frame)
                      when (and (eq source (first picture)) (eq entry (fifth picture)) (equal part (sixth picture)))
                        do (when (zerop index) (return (fourth picture))) (decf index))
                (a:bounds entry))))))))

(defun tracking-p (surface)
  (and *picture-host* (eq surface (a:app-surface *picture-host*))))

(defun picture-matrix (matrix)
  (cond ((null matrix) *picture-matrix*) ((null *picture-matrix*) matrix)
        (t (lisp-graphics/ui/layout::multiply *picture-matrix* matrix))))

(defun clipped-picture (box)
  (cons (cons (and *picture-matrix* (lisp-graphics/ui/layout:invert *picture-matrix*)) box) *picture-clips*))

(defmethod lisp-graphics/paint:call-with-group :around (surface matrix alpha function)
  (if (tracking-p surface)
      (let ((*picture-host* (when (plusp alpha) *picture-host*)) (*picture-matrix* (picture-matrix matrix))) (call-next-method))
      (call-next-method)))

(defmethod lisp-graphics/paint:call-with-clip :around (surface x y w h function)
  (if (tracking-p surface)
      (let ((*picture-clips* (clipped-picture (list x y w h)))) (call-next-method))
      (call-next-method)))

(defmethod lisp-graphics/paint:call-with-stage :around (surface x y w h columns rows nearest function)
  (if (not (tracking-p surface)) (call-next-method)
      (let* ((scale (min (/ w columns) (/ h rows)))
             (left (+ x (/ (- w (* columns scale)) 2))) (top (+ y (/ (- h (* rows scale)) 2)))
             (*picture-matrix* (picture-matrix (list scale 0 0 scale left top)))
             (*picture-clips* (clipped-picture (list 0 0 columns rows))))
        (call-next-method))))

(defmethod lisp-graphics/paint:picture :after (surface (source symbol) x y w h &key region nearest (alpha 1))
  (declare (ignore region nearest))
  (when (and (tracking-p surface) (plusp alpha) (plusp w) (plusp h)
             (or (null *picture-matrix*) (lisp-graphics/ui/layout:invert *picture-matrix*)))
    (let ((version (or (gethash source *picture-versions*)
                       (setf (gethash source *picture-versions*) (ignore-errors (resource:published-revision source)))))
          (box (list x y w h)))
      (push (list source version (clipped-picture box) (lisp-graphics/ui/layout:map-rectangle *picture-matrix* box) shown:*painting* lisp-graphics/paint:*part*)
            (painted-frame-pictures *painting-frame*)))))

(defun inside-picture-p (clip x y)
  (multiple-value-bind (u v) (lisp-graphics/ui/layout:map-point (car clip) x y)
    (lisp-graphics/ui/layout:contains-point-p (cdr clip) u v)))

(defun picture-at (project frame x y active)
  (loop with pictures = (painted-frame-pictures frame)
        for (name version clips box entry part) in pictures for i from 0
        when (every (lambda (clip) (inside-picture-p clip x y)) clips)
          do (when (and active entry
                        (loop for item in (painted-frame-entries frame) until (eq item entry) thereis (eq item active)))
               (return nil))
             (let ((form (find name (project-resources project) :key #'resource-name :test #'string-equal)))
               (when form
                 (let ((index (count-if (lambda (item) (and (eq name (first item)) (eq entry (fifth item)) (equal part (sixth item)))) pictures :end i)))
                   (return (values (d:reference (project-path project (resource-file form)) :resource (resource-name form) :image version)
                                   box (when entry (append (entry-key entry) (list name index part))))))))
             (return nil)))

(defgeneric pick (view x y)
  (:method (view x y)
    (let ((project (or (gethash view *shown*) (error "~A does not show a project" view))))
      (multiple-value-bind (found box) (controls-at project (a:app-scene view) view (list 0 0 (a:app-width view) (a:app-height view)) x y)
        (let* ((frame (unless (ui:dialog-open-p view) (painted-frame-of view)))
               (active (a:inspect-at view x y))
               (entry (or (and frame box (find-if (lambda (item) (and (a::over-p item x y) (equalp box (a:bounds item))))
                                                   (painted-frame-entries frame))) active)))
          (multiple-value-bind (asset bounds key) (when frame (picture-at project frame x y active))
            (values (first found) found box asset bounds (if asset key (entry-key entry)))))))))
