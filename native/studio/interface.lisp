(in-package #:lisp-graphics/studio/native)

(defclass interface-page (design-page)
  ((selected :initform "start" :accessor selected-key)
   (mode :initform :layout :accessor page-mode)
   (state :initform :normal :accessor style-state)
   (scope :initform :class :accessor style-scope)
   (host :initform nil :accessor shown-host)
   (class :initform nil :accessor shown-class)
   (tree :initform nil :accessor shown-tree)
   (marks :initform nil :accessor shown-marks)
   (target :initform nil :accessor shown-target)
   (outline :initform nil :accessor shown-outline)
   (gesture :initform nil :accessor resize-gesture)
   (copied :initform nil :accessor copied-control)))

(defmethod page-title ((page interface-page)) "Interface")
(defmethod hint ((page interface-page))
  (if (eq (page-mode page) :style)
      "Italic values come from other rules. Enter applies a value. Clear it to remove the override."
      "Drop into a row or column, or before a control. Drag the corner to resize. Arrows reorder, Ctrl+C and Ctrl+V copy."))

(defmethod refresh ((page interface-page)) (setf (shown-tree page) nil (resize-gesture page) nil))
(defmethod core:leave ((page interface-page) host) (declare (ignore host)) (release-shown page))

(defun selected-control (page)
  (or (b:find-control (page-design page) (selected-key page))
      (progn (setf (selected-key page) (b:control-key (b:design-root (page-design page))))
             (b:design-root (page-design page)))))

(defun edit-control (page control operation &rest inputs)
  (let ((designer (page-designer page)))
    (apply #'commit-edit designer operation
           (d:reference (studio:window-path (designer-window designer)) :control (b:control-key control)
                        :within (studio:window-class (designer-window designer)))
           inputs)))
(defun control-keys (page) (mapcar #'b:control-key (b:controls (page-design page))))

;;; The component itself

(defun release-shown (page)
  (let ((host (shiftf (shown-host page) nil)))
    (when host (ignore-errors (core:unmount (a:app-scene host))))))

(defun shown-component (page)
  (let ((class (loaded-p (page-designer page))))
    (unless (and (shown-host page) (eq class (shown-class page)))
      (release-shown page)
      (let* ((component (make-instance class)) (host (a:make-app :scene component)))
        (core:mount component host)
        (setf (shown-host page) host (shown-class page) class)))
    (a:app-scene (shown-host page))))

(defun shown-view (page)
  (or (shown-tree page)
      (let ((marks (make-hash-table :test #'eq)))
        (setf (shown-marks page) marks
              (shown-tree page) (b:with-marks (marks) (b:draw-view (page-design page) (shown-component page)))))))

(defun pick-control (key prefix label &key (style :item) (w :grow) (h 32))
  (a:control :role :button :id (title "design-~A-~A" prefix key) :on '(:design :select) :arg key :title label
             :drop (list :design :drop key) :style style :w w :h h))

(defun paint-shown (app x y width height)
  (let* ((page (designer-page (designer (a:app-value app)))) (design (page-design page)) (surface (a:app-surface app))
         (selection (selected-key page)) (state (style-state page)) (controls (a:app-controls app)) (focus (a:app-focus app))
         (tree (shown-view page)) (placed nil)
         (css:*preview* (lambda (name)
                          (when (and (equal name selection) (not (eq state :normal))) (list (string-downcase state))))))
    (setf (shown-target page) nil (shown-outline page) nil)
    (unwind-protect
         (progn (setf (a:app-controls app) nil (a:app-focus app) nil)
                (setf placed (b:with-marks ((shown-marks page)) (a:compose-tree app tree x y width height))))
      (setf (a:app-controls app) controls (a:app-focus app) focus))
    (layout:walk-visible
     placed
     (lambda (p bounds parent)
       (let* ((node (layout:placed-node p)) (control (b:control-of design (shown-marks page) node)))
         (if (null control) parent
             (let ((item (a::entry (pick-control (b:control-key control) "pick" "") bounds (layout:rectangle p) parent p (a:app-scene app))))
               (push item (a:app-controls app))
               (when (equal selection (b:control-key control))
                 (push bounds (shown-outline page))
                 (unless (shown-target page) (setf (shown-target page) node)))
               item))))
     (list x y width height))
    (dolist (bounds (shown-outline page))
      (destructuring-bind (u v w h) bounds
        (when (resize-gesture page) (setf (values w h) (values-list (resize-gesture page))))
        (p:rect surface u v w h #x1575e2 0 2)
        (p:rect surface (- (+ u w) 5) (- (+ v h) 5) 10 10 (a:ink app :accent))))
    (when (and (typep (selected-control page) 'b:call) (= 1 (length (shown-outline page))))
      (destructuring-bind (u v w h) (first (shown-outline page))
        (let ((corner (list (- (+ u w) 7) (- (+ v h) 7) 14 14)))
          (push (a::entry (a:control :id "design-corner" :role :separator :drag '(:design :resize) :w 14 :h 14)
                          corner corner nil nil (a:app-scene app))
                (a:app-controls app)))))))

(defun paint-safely (app x y width height)
  (let ((designer (designer (a:app-value app))))
    (handler-case (paint-shown app x y width height)
      (error (e)
        (setf (designer-trouble designer) (princ-to-string e))
        (a:invalidate app)))))

(defmethod middle ((page interface-page))
  (let ((designer (page-designer page)))
    (if (and (page-design page) (loaded-p designer) (null (designer-trouble designer)) (null (designer-loader designer)))
        (a:column (list (a:control :role :canvas :id "design-surface" :painter #'paint-safely :w :grow :h :grow))
                  :pad 14 :w :grow :h :grow :bg :bar)
        (window-prompt designer))))

;;; Tree and palette

(defun control-tree (page)
  (labels ((visit (control depth)
             (let ((key (b:control-key control)))
               (cons (pick-control key "tree" (title "~VA~A" (* 4 depth) "" (b:control-label control))
                                   :style (if (equal key (selected-key page)) :selected :item))
                     (loop for child in (b:control-children control) append (visit child (1+ depth)))))))
    (visit (b:design-root (page-design page)) 0)))

(defun design-palette (page)
  (b:palette (find-package (string-upcase (b:design-package (page-design page))))))

(defmethod rail ((page interface-page))
  (append (window-list (page-designer page))
          (when (page-design page)
            (append (cons (db-heading "VIEW") (control-tree page))
                    (list (db-heading "ADD CONTROL"))
                    (loop for (a b) on (design-palette page) by #'cddr
                          collect (apply #'db-row
                                         (loop for (operator) in (remove nil (list a b)) for name = (string-downcase operator)
                                               collect (db-button (title "add-~A" name) (title "+ ~A" name) :add operator))))))))

;;; Properties

(defgeneric control-fields (control page))

(defmethod control-fields ((control b:control) page)
  (append
   (event-fields control)
   (when (b:control-parent control)
     (list (db-heading "ARRANGE")
           (db-row (db-button "earlier" "Earlier" :shift -1) (db-button "later" "Later" :shift 1))
           (db-row (db-button "copy" "Copy" :copy) (db-button "paste" "Paste" :paste nil :button :grow (null (copied-control page))))
           (db-row (db-button "in-row" "Into row" :group 'ui:row) (db-button "in-column" "Into column" :group 'ui:column))
           (db-button "delete" "Delete" :delete)))))

(defmethod control-fields ((control b:block-control) page)
  (append (list (a:caption "Computed by this code. Move it whole, or edit it." :style :small :w :grow))
          (loop for line in (uiop:split-string (b:control-text control) :separator '(#\Newline)) repeat 12
                collect (a:caption line :style :code :w :grow))
          (call-next-method)))

(defmethod control-fields ((control b:call) page)
  (append
   (loop for property in (b:properties control)
         unless (member property '(:style :stylesheet))
           collect (db-field (title "prop-~(~A~)" property)
                             (title "~A~:[~; ƒ~]" (string-capitalize property) (b:computed-property-p control property))
                             :prop (or (b:property-text control property) "") property))
   (call-next-method)))

(defun event-fields (control)
  (when (b:event-property control)
    (list (db-button "handler" (title "Open :~A" (or (b:property-text control (b:event-property control)) "")) :handler))))

(defun style-selector (page)
  (let* ((control (selected-control page)) (state (style-state page))
         (class (first (remove "" (uiop:split-string (or (b:property-text control :class) "")) :test #'equal)))
         (id (b:property-text control :id))
         (base (cond ((and class (eq :class (style-scope page))) (title ".~A" class)) (id (title "#~A" id)))))
    (when base (title "~A~A" base (if (eq state :normal) "" (title ":~(~A~)" state))))))

(defun style-value (page property)
  (let ((selector (style-selector page)))
    (if selector (b:rule-value (b:find-rule (page-design page) selector) property)
        (b:inline-value (selected-control page) property))))

(defun apply-style (page property text)
  (let ((selector (style-selector page)))
    (if selector (edit-control page (selected-control page) :set-property :property property :value text :selector selector)
        (edit-control page (selected-control page) :set-property :property property :value text :scope :instance))))

(defun shown-value (property value)
  (cond ((null value) "")
        ((and (integerp value) (search "COLOR" (symbol-name property))) (title "#~6,'0X" value))
        (t (string-downcase (princ-to-string value)))))

(defun style-field (page property label)
  (let* ((local (style-value page property)) (target (shown-target page))
         (computed (when target (getf (css:values-of target) property)))
         (field (a:field (title "design-css-~(~A~)" property) (or local (shown-value property computed))
                         (list :design :css property) :w :grow)))
    (db-row (a:caption label :w 72 :style :small)
            (if (or local (null computed)) field (ui:styled field :style '(:color "#8696a7" :font-style "italic"))))))

(defun style-fields (page)
  (let* ((control (selected-control page)) (class (or (b:property-text control :class) "")) (state (style-state page))
         (scope (if (equal "" class) :id (style-scope page))) (target (shown-target page)))
    (append
     (list (db-field "class" "Class" :prop class :class)
           (db-row (mode-button "by-id" "This control" :scope :id scope)
                   (mode-button "by-class" "Class" :scope :class scope (equal "" class)))
           (apply #'db-row (loop for k in '(:normal :hover :active :focus) for label in '("Base" "Hover" "Down" "Focus")
                                 collect (mode-button (title "state-~(~A~)" k) label :state k state
                                                      (and (not (eq k :normal)) (null (style-selector page))))))
           (a:caption (or (style-selector page) ":style on this control") :style :code :fg :accent :w :grow)
           (apply #'db-row (loop for hex in '("#272a43" "#475cba" "#147769" "#da6446" "#ffb55c" "#fff3de") for i from 0
                                 collect (ui:styled (db-button (title "fill-~D" i) "" :swatch hex)
                                                    :style (list :background-color hex :border-radius 5)))))
     (loop for (property label) in '((:background-color "Fill") (:color "Text") (:border-radius "Radius") (:border-color "Border")
                                     (:border-width "Stroke") (:font-family "Font") (:font-size "Size") (:font-weight "Weight")
                                     (:text-align "Align") (:font-style "Style"))
           collect (style-field page property label))
     (when target
       (cons (db-heading "COMPUTED STYLE")
             (loop for (k v) on (css:values-of target) by #'cddr
                   collect (a:caption (title "~(~A~)  ~A   ~A" k (shown-value k v) (css:source-of target k)) :style :small :w :grow)))))))

(defmethod fields ((page interface-page))
  (when (page-design page)
    (let ((control (selected-control page)) (mode (page-mode page)))
      (list* (db-row (a:caption (string-upcase (b:control-label control)) :style :section :fg :subtle :w :grow)
                     (db-button "source" "Edit source" :source nil :quiet 94))
             (db-row (mode-button "layout-tab" "Layout" :mode :layout mode)
                     (mode-button "style-tab" "Style" :mode :style mode (not (typep control 'b:call))))
             (if (and (eq mode :style) (typep control 'b:call)) (style-fields page) (control-fields control page))))))

;;; Verbs

(defmethod perform ((page interface-page) (verb (eql :select)) key)
  (setf (selected-key page) key (style-state page) :normal (style-scope page) :id))
(defmethod perform ((page interface-page) (verb (eql :mode)) mode) (setf (page-mode page) mode (style-state page) :normal))
(defmethod perform ((page interface-page) (verb (eql :scope)) scope) (setf (style-scope page) scope))
(defmethod perform ((page interface-page) (verb (eql :state)) state) (setf (style-state page) state))
(defmethod perform ((page interface-page) (verb (eql :css)) change) (apply-style page (first change) (second change)))
(defmethod perform ((page interface-page) (verb (eql :swatch)) color) (apply-style page :background-color color))

(defmethod perform ((page interface-page) (verb (eql :prop)) change)
  (destructuring-bind (property text) change
    (let ((control (selected-control page)))
      (if (and (b:computed-property-p control property) (string/= text (b:property-text control property)))
          (ask (page-app page) (title "Replace ~A with ~A?" (b:property-text control property) text) :replace (list property text))
          (perform page :replace change)))))

(defmethod perform ((page interface-page) (verb (eql :replace)) change)
  (destructuring-bind (property text) change
    (edit-control page (selected-control page) :set-property :property property :value text)
    (when (and (eq property :id) (string/= "" text)) (setf (selected-key page) text))))

(defun insert-text (page destination text &optional before)
  (let ((known (control-keys page)))
    (edit-control page destination :insert :text text :before (and before (b:control-key before)))
    (let ((new (find-if-not (lambda (key) (member key known :test #'equal)) (control-keys page))))
      (when new (setf (selected-key page) new)))))

(defgeneric drop-place (control)
  (:method ((control b:control)) (if (b:control-parent control) (values (b:control-parent control) control) control))
  (:method ((control b:container)) control))

(defmethod perform ((page interface-page) (verb (eql :add)) operator)
  (multiple-value-bind (container before) (drop-place (selected-control page))
    (insert-text page container (b:new-control (page-design page) operator) before)))

(defmethod perform ((page interface-page) (verb (eql :drop)) drop)
  (destructuring-bind (key from) drop
    (let ((design (page-design page)) (name (subseq from (1+ (or (position #\- from :start 7) 6)))))
      (multiple-value-bind (container before) (drop-place (b:find-control design key))
        (if (uiop:string-prefix-p "design-add-" from)
            (insert-text page container (b:new-control design (car (find name (design-palette page) :test #'string-equal :key #'car))) before)
            (let ((control (b:find-control design name)))
              (when (and control (string/= key name))
                (edit-control page control :move :to (b:control-key container) :before (and before (b:control-key before))))))))))

(defmethod perform ((page interface-page) (verb (eql :shift)) amount)
  (let* ((control (selected-control page)) (parent (b:control-parent control)) (siblings (and parent (b:control-children parent)))
         (at (position control siblings)) (to (and at (+ at amount))))
    (when (and to (<= 0 to (1- (length siblings))))
      (let ((before (nth (if (minusp amount) to (1+ to)) siblings)))
        (edit-control page control :move :to (b:control-key parent) :before (and before (b:control-key before)))
        (unless (b:property-text control :id) (setf (selected-key page) (title "~A.~D" (b:control-key parent) to)))))))

(defmethod perform ((page interface-page) (verb (eql :copy)) arg)
  (declare (ignore arg))
  (setf (copied-control page) (b:copy-control (selected-control page))))
(defmethod perform ((page interface-page) (verb (eql :paste)) arg)
  (declare (ignore arg))
  (when (copied-control page)
    (multiple-value-bind (container before) (drop-place (selected-control page))
      (insert-text page container (copied-control page) before))))
(defmethod perform ((page interface-page) (verb (eql :group)) operator)
  (edit-control page (selected-control page) :group :operator (title "~A~(~A~)" (b:prefix (page-design page)) operator)))
(defmethod perform ((page interface-page) (verb (eql :delete)) arg)
  (declare (ignore arg))
  (let ((control (selected-control page)))
    (edit-control page control :remove)
    (setf (selected-key page) (b:control-key (b:control-parent control)))))

(defmethod perform ((page interface-page) (verb (eql :resize)) drag)
  (destructuring-bind (kind x y &rest more) drag
    (declare (ignore more))
    (destructuring-bind (u v w h) (first (shown-outline page))
      (declare (ignore w h))
      (setf (resize-gesture page) (list (max 8 (round (- x u))) (max 8 (round (- y v)))))
      (when (eq kind :up)
        (destructuring-bind (width height) (shiftf (resize-gesture page) nil)
          (edit-control page (selected-control page) :resize :width width :height height))))))

(defmethod perform ((page interface-page) (verb (eql :source)) arg)
  (declare (ignore arg))
  (let ((designer (page-designer page)))
    (show-source designer (studio:window-path (designer-window designer))
                 (lisp-graphics/source:form-start (b:control-form (selected-control page))))))

(defmethod perform ((page interface-page) (verb (eql :handler)) arg)
  (declare (ignore arg))
  (let* ((designer (page-designer page)) (control (selected-control page)) (project (designer-project designer))
         (action (b:property-text control (b:event-property control))) (class (studio:window-class (designer-window designer))))
    (unless (studio:handler-place project class action)
      (apply-edit designer (studio:add-handler project class action :preview t)))
    (multiple-value-bind (path at) (studio:handler-place project class action)
      (show-source designer path at)
      (note (title ":~A in ~A" action (file-namestring path))))))

(defmethod page-key ((page interface-page) code command)
  (let ((verb (cond ((and command (= code 6)) '(:copy)) ((and command (= code 25)) '(:paste))
                    ((member code '(82 80)) '(:shift -1)) ((member code '(81 79)) '(:shift 1))
                    ((member code '(76 42)) '(:delete)))))
    (when (and verb (page-design page))
      (handle-action (page-app page) (list :design (first verb)) (second verb))
      t)))
