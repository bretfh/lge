(in-package #:lisp-graphics/studio/native)

(defclass interface-page (design-page)
  ((selected :initform "start" :accessor selected-key)
   (others :initform nil :accessor other-keys)
   (places :initform nil :accessor shown-places)
   (guides :initform nil :accessor shown-guides)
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
      "Dim values come from other rules. Enter applies a value. Clear it to remove the override."
      "Drag an edge to resize. Shift+click chooses several. Arrows reorder, Shift+arrows resize, Escape goes out."))

(defmethod refresh ((page interface-page)) (setf (shown-tree page) nil (resize-gesture page) nil))
(defmethod core:leave ((page interface-page) host) (declare (ignore host)) (release-shown page))

(defun selected-control (page)
  (or (b:find-control (page-design page) (selected-key page))
      (progn (setf (selected-key page) (b:control-key (b:design-root (page-design page))))
             (b:design-root (page-design page)))))

(defun other-controls (page)
  (setf (other-keys page) (remove-if-not (lambda (key) (b:find-control (page-design page) key)) (remove (selected-key page) (other-keys page) :test #'equal)))
  (mapcar (lambda (key) (b:find-control (page-design page) key)) (other-keys page)))
(defun others-input (page) (when (other-controls page) (list :others (coerce (other-keys page) 'vector))))
(defun edit-selected (page operation &rest inputs) (apply #'edit-control page (selected-control page) operation (append inputs (others-input page))))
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
    (when host (ignore-errors (ui:close-view host)))))

(defun shown-component (page)
  (let ((class (loaded-p (page-designer page))))
    (unless (and (shown-host page) (eq class (shown-class page)))
      (release-shown page)
      (setf (shown-host page) (ui:open-view (make-instance class)) (shown-class page) class))
    (app:root (shown-host page))))

(defun shown-view (page)
  (or (shown-tree page)
      (let ((marks (make-hash-table :test #'eq)))
        (setf (shown-marks page) marks
              (shown-tree page) (b:with-marks (marks) (b:draw-view (page-design page) (shown-component page)))))))

(defun pick-control (key prefix label &key (style :item) (width :grow) (height 32))
  (ui:button label :id (title "design-~A-~A" prefix key) :on-activate :select :on-drop :drop :subject key :accessible-name label :style style :width width :height height))

(ui:defwidget (design-canvas ui:control) (page :help "The Interface page whose window it shows."))
(defmethod ui:paint-content ((node design-canvas) app surface placed visible)
  (declare (ignore app surface visible))
  (let* ((page (design-canvas-page node)) (designer (page-designer page)))
    (multiple-value-bind (x y width height) (ui:content-box placed)
      (handler-case (paint-shown page x y width height)
        (error (e)
          (setf (designer-trouble designer) (princ-to-string e))
          (ui:invalidate page))))))

(defun paint-shown (page x y width height)
  (let* ((design (page-design page)) (selection (selected-key page)) (state (style-state page)) (surface p:*surface*) (tree (shown-view page))
         (shown (b:with-marks ((shown-marks page))
                  (ui:paint-view tree x y width height
                                 :states (lambda (name) (when (and (equal name selection) (not (eq state :normal))) (list (string-downcase state))))))))
    (setf (shown-target page) nil (shown-outline page) nil (shown-places page) nil)
    (loop for (node visible place) in shown for control = (b:control-of design (shown-marks page) node)
          when control
            do (let ((key (b:control-key control)))
                 (apply #'ui:place-control (pick-control key "pick" "") visible)
                 (push (cons key place) (shown-places page))
                 (when (member key (other-keys page) :test #'equal)
                   (destructuring-bind (u v w h) visible (p:rect surface u v w h (ui:ink :accent) 0 1)))
                 (when (equal selection key)
                   (push visible (shown-outline page))
                   (unless (shown-target page) (setf (shown-target page) node)))))
    (dolist (bounds (shown-outline page))
      (destructuring-bind (u v w h) bounds
        (when (resize-gesture page) (destructuring-bind (width height) (resize-gesture page) (setf w (or width w) h (or height h))))
        (p:rect surface u v w h (ui:ink :outline) 0 2)))
    (loop for (u v w h) in (shown-guides page) do (p:rect surface u v w h (ui:ink :accent)))
    (when (and (typep (selected-control page) 'b:call) (= 1 (length (shown-outline page))))
      (loop for (id verb u v w h) in (selection-handles page (selected-control page))
            do (p:rect surface (+ u 2) (+ v 2) (- w 4) (- h 4) (ui:ink :accent) 2)
               (ui:place-control (ui:control :id (title "design-~A" id) :role :separator :drag verb :w w :h h) u v w h)))))

(defun shown-place (page control) (rest (assoc (b:control-key control) (shown-places page) :test #'equal)))
(defgeneric selection-handles (page control)
  (:documentation "The handles over CONTROL, as (ID VERB X Y WIDTH HEIGHT).")
  (:method ((page interface-page) (control b:control))
    (destructuring-bind (u v w h) (first (shown-outline page))
      (list (list "right" :widen (- (+ u w) 5) (- (+ v (/ h 2)) 10) 10 20)
            (list "bottom" :heighten (- (+ u (/ w 2)) 10) (- (+ v h) 5) 20 10)
            (list "corner" :resize (- (+ u w) 7) (- (+ v h) 7) 14 14))))
  (:method ((page interface-page) (control b:container))
    (let ((places (remove nil (mapcar (lambda (child) (shown-place page child)) (b:control-children control)))))
      (if (or (null (rest places)) (not (member :gap (b:properties control)))) (call-next-method)
          (destructuring-bind ((u v w h) (x y i j) &rest more) places
            (declare (ignore more))
            (cons (if (stacked-p (first places) (second places))
                      (list "gap" :space (- (+ x (/ (min w i) 2)) 12) (- (/ (+ v h y) 2) 5) 24 10)
                      (list "gap" :space (- (/ (+ u w x) 2) 5) (- (+ y (/ (min h j) 2)) 12) 10 24))
                  (call-next-method)))))))
(defun stacked-p (a b) (>= (second b) (+ (second a) (fourth a) -1)))

(defgeneric guided (page length start axis)
  (:documentation "LENGTH from START, moved to an edge or a size that another control already has, and the line to show for it.")
  (:method ((page interface-page) length start axis)
    (let ((best nil))
      (unless (member :control (ui:modifiers (page-app page)))
        (loop for (key . place) in (shown-places page)
              unless (equal key (selected-key page))
                do (destructuring-bind (u v w h) place
                     (multiple-value-bind (from size line) (ecase axis (:width (values u w (lambda (at) (list at v 1 h)))) (:height (values v h (lambda (at) (list u at w 1)))))
                       (loop for at in (list from (+ from size) (+ start size)) for far = (abs (- (+ start length) at))
                             when (and (< far 6) (< start at) (or (null best) (< far (first best)))) do (setf best (list far at (funcall line at))))))))
      (if best (values (round (- (second best) start)) (third best)) (values length nil)))))

(defmethod middle ((page interface-page))
  (let ((designer (page-designer page)))
    (if (and (page-design page) (loaded-p designer) (null (designer-trouble designer)) (null (designer-loader designer)))
        (ui:column
         (list (ui:row (list (studio-icon :scene :accent)
                             (studio-text (studio:window-class (designer-window designer)) "body strong")
                             (studio-text (file-namestring (studio:window-path (designer-window designer))) "tiny subtle")
                             (studio-text (title "Line ~D" (lisp-graphics/source:line-at (window-text designer)
                                                            (lisp-graphics/source:form-start (b:control-form (selected-control page)))))
                                          "tiny accent" 82))
                       :height 32 :align :center :gap 6)
               (design-canvas :id "design-surface" :role :canvas :page page :width :grow :height :grow))
         :padding 14 :width :grow :height :grow :class "bar" :gap 8)
        (window-prompt designer))))

;;; Tree and palette

(defun property-caption (name)
  (case name
    (ui:number-field "Number") (ui:text-field "Text field") (ui:list-view "List")
    (:id "ID") (:accessible-name "Screen reader") (:on-activate "On activation")
    (t (string-capitalize (substitute #\Space #\- (string name))))))

(defun control-caption (control)
  (if (typep control 'b:block-control) "Dynamic content"
      (let ((name (loop for key in '(:id :text :label :class)
                        for value = (b:property-text control key)
                        when (and value (not (b:computed-property-p control key))) return value)))
        (title "~A~@[  ·  ~A~]" (property-caption (b:call-operator control)) name))))

(defun control-tree (page)
  (ui:tree :id "design-tree" :roots (list (b:design-root (page-design page))) :opened t :width :grow :height :grow
           :children-of #'b:control-children :key-of #'b:control-key :label-of #'control-caption
           :selected (selected-key page) :on-select :select :on-drop :drop))

(defun design-palette (page)
  (b:palette (find-package (string-upcase (b:design-package (page-design page))))))

(defmethod rail ((page interface-page))
  (if (page-design page)
      (ui:split :id "design-palette-split" :direction :column :sized :second :start 224 :minimum 112 :width :grow :height :grow
                :sides (list (ui:column (append (window-list (page-designer page)) (list (studio-heading "Controls" (studio-text (princ-to-string (length (control-keys page))) "subtle tiny" 34)) (control-tree page))) :width :grow :height :grow :gap 4)
                             (ui:column (list (db-heading "ADD CONTROL")
                                             (rows "design-palette" (loop for (a b) on (design-palette page) by #'cddr
                                                             collect (apply #'db-row
                                                                            (loop for (operator) in (remove nil (list a b)) for name = (string-downcase operator)
                                                                                  collect (db-button (title "add-~A" name) (property-caption operator) :add operator)))) 36)) :width :grow :height :grow :gap 4)))
      (window-list (page-designer page))))

(defmethod page-choice ((page interface-page))
  (when (page-design page)
    (let* ((designer (page-designer page)) (window (designer-window designer)) (path (enough-namestring (studio:window-path window) (designer-directory designer))))
      (loop for key in (cons (selected-key page) (other-keys page))
            when (b:find-control (page-design page) key) collect (d:reference path :control key :within (studio:window-class window))))))
(defmethod show-choice ((kind (eql :control)) designer references)
  (let* ((first (first references)) (page (page-of designer 'interface-page))
         (window (find-if (lambda (window) (and (equal (d:reference-within first) (studio:window-class window)) (same-file-p designer first (studio:window-path window)))) (designer-windows designer))))
    (when window
      (unless (eq window (designer-window designer)) (open-window designer window))
      (show-page designer 'interface-page)
      (choose-control page (d:reference-id first))
      (setf (other-keys page) (mapcar #'d:reference-id (rest references))))))

;;; Properties

(defgeneric control-fields (control page))

(defmethod control-fields ((control b:control) page)
  (append
   (event-fields control)
   (list (db-row (db-button "parent" "Container" :outward nil :button :grow (null (b:control-parent control))) (db-button "beside" "All beside" :beside nil :button :grow (null (b:control-parent control)))
                 (db-button "alike" "Same kind" :alike)))
   (when (other-controls page) (list (ui:label (title "~D controls selected. A change applies to all of them." (1+ (length (other-keys page)))) :style :small :class "accent" :width :grow)))
   (when (b:control-parent control)
     (list (db-heading "ARRANGE")
           (db-row (db-button "earlier" "Earlier" :shift -1) (db-button "later" "Later" :shift 1))
           (db-row (db-button "copy" "Copy" :copy) (db-button "paste" "Paste" :paste nil :button :grow (null (copied-control page))))
           (db-row (db-button "in-row" "Into row" :group 'ui:row) (db-button "in-column" "Into column" :group 'ui:column))
           (db-button "delete" "Delete" :delete)))))

(defmethod control-fields ((control b:block-control) page)
  (append (list (studio-section "Generated by Lisp")
                (studio-text "Edit source to change this block." "body subtle"))
          (call-next-method)))

(defun control-property (control key)
  (let ((computed (b:computed-property-p control key)) (text (b:property-text control key))
        (description (b:describe-argument control key)))
    (ui:property-row (title "design-prop-~(~A~)" key)
                     (list* :label (title "~A~:[~; ƒ~]" (property-caption key) computed) description)
                     (if computed text (b:literal-value description text))
                     :computed computed :on-change :prop :subject (aimed key) :label-width 114)))

(defmethod control-fields ((control b:call) page)
  (let* ((keys (remove-if (lambda (k) (member k '(:style :stylesheet))) (b:offered-properties control)))
         (layout '(:width :height :gap :padding :align :justify :class))
         (events (remove-if-not (lambda (k) (or (member k '(:subject :disabled)) (uiop:string-prefix-p "ON-" (string k)))) keys)))
    (append
     (loop for (name properties) in (list (list "Content" (remove-if (lambda (k) (or (member k layout) (member k events))) keys))
                                          (list "Size and layout" (remove-if-not (lambda (k) (member k keys)) layout))
                                          (list "Interaction" events))
           when properties append (cons (studio-section name) (loop for key in properties collect (control-property control key))))
     (call-next-method))))

(defun event-fields (control)
  (when (b:event-property control)
    (list (db-button "handler" "Open event handler" :handler))))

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
  (let* ((control (selected-control page)) (class-p (and (eq :class (style-scope page)) (string/= "" (or (b:property-text control :class) "")))) (state (style-state page)))
    (apply #'edit-selected page :set-property :property property :value text
           (append (when class-p (list :selector (style-selector page))) (unless (eq state :normal) (list :state (string-downcase state)))))))

(defparameter *style-sections*
  '(("FILL" :background-color :background-image :background-size :opacity)
    ("TYPE" :color :font-family :font-size :font-weight :font-style :line-height :letter-spacing :text-align :text-overflow :white-space)
    ("SPACING" :padding-top :padding-right :padding-bottom :padding-left :margin-top :margin-right :margin-bottom :margin-left :row-gap :column-gap)
    ("SIZE" :width :height :min-width :max-width :min-height :max-height :aspect-ratio)
    ("LAYOUT" :display :flex-direction :flex-wrap :justify-content :align-items :align-self :flex-grow :flex-shrink :flex-basis
     :grid-template-columns :grid-template-rows :grid-column :grid-row :overflow)
    ("PLACE" :position :top :right :bottom :left :z-index)
    ("STROKE" :border-width :border-color :border-radius :outline-width :outline-color :outline-offset)
    ("EFFECTS" :box-shadow :transform :transition :cursor)))

(defun shown-value (property value)
  (if value (handler-case (lisp-graphics/ui/property:write-value (lisp-graphics/ui/property:find-style-property property) value) (error () (string-downcase (princ-to-string value)))) ""))

(defun style-caption (property)
  (case property
    (:background-color "Fill color") (:background-image "Image") (:background-size "Image size")
    (:grid-template-columns "Columns") (:grid-template-rows "Rows") (:justify-content "Justify")
    (:letter-spacing "Tracking") (:text-decoration-line "Decoration")
    (t (property-caption property))))

(defun style-field (page property)
  (let* ((local (style-value page property)) (target (shown-target page)) (computed (when target (getf (css:values-of target) property)))
         (row (ui:property-row (title "design-css-~(~A~)" property)
                               (list* :label (style-caption property)
                                      (lisp-graphics/ui/property:describe-property (lisp-graphics/ui/property:find-style-property property)))
                               (or local (when computed (shown-value property computed))) :on-change :css :subject (aimed property) :label-width 118)))
    (if local row (ui:styled row :style '(:opacity "86%")))))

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
           (ui:label (or (style-selector page) ":style on this control") :style :code :class "accent" :width :grow)
           (apply #'db-row (loop for hex in '("#272a43" "#475cba" "#147769" "#da6446" "#ffb55c" "#fff3de") for i from 0
                                 collect (ui:styled (ui:button "" :id (title "design-fill-~D" i) :on-activate :swatch :value hex
                                                               :width :grow :accessible-name (title "Fill ~A" hex))
                                                    :style (list :background-color hex :border-radius 5)))))
     (loop for (label . properties) in *style-sections*
           append (cons (db-heading label) (loop for property in properties when (lisp-graphics/ui/property:find-style-property property) collect (style-field page property))))
     (when target
       (cons (db-heading "COMPUTED STYLE")
             (loop for (k v) on (css:values-of target) by #'cddr
                   collect (ui:label (title "~(~A~)  ~A   ~A" k (shown-value k v) (css:source-of target k)) :style :small :width :grow)))))))

(defmethod fields ((page interface-page))
  (when (page-design page)
    (let ((control (selected-control page)) (mode (page-mode page)))
      (ui:column (list (db-row (studio-text (control-caption control) "strong accent" :grow 32)
                     (db-button "source" "Edit source" :source nil :button 101))
             (db-row (mode-button "layout-tab" "Layout" :mode :layout mode)
                     (mode-button "style-tab" "Style" :mode :style mode (not (typep control 'b:call))))
             (rows "design-rail-interface-right"
                   (if (and (eq mode :style) (typep control 'b:call)) (style-fields page) (control-fields control page)) 40))
                 :gap 5 :width :grow :height :grow))))

;;; Verbs

(defmethod perform ((page interface-page) (verb (eql :select)) key)
  (when (consp key) (setf key (first key)))
  (if (member :shift (ui:modifiers (page-app page)))
      (let ((old (selected-key page)))
        (cond ((equal key old) (when (other-keys page) (setf (selected-key page) (pop (other-keys page)))))
              ((member key (other-keys page) :test #'equal) (setf (other-keys page) (remove key (other-keys page) :test #'equal)))
              (t (push old (other-keys page)) (setf (selected-key page) key))))
      (progn (setf (other-keys page) nil) (choose-control page key))))
(defun show-pages (page control)
  (loop for inner = control then outer for outer = (and inner (b:control-parent inner)) while outer
        do (let ((key (b:page-key inner)))
             (when key (setf (ui:control-state (page-app page) (b:control-key outer)) key)))))
(defun choose-control (page key)
  (let ((control (and (page-design page) (b:find-control (page-design page) key)))) (when control (show-pages page control)))
  (setf (selected-key page) key (style-state page) :normal (style-scope page) :id))
(defun choose-controls (page controls)
  (let ((keys (mapcar #'b:control-key controls)))
    (unless (member (selected-key page) keys :test #'equal) (setf (selected-key page) (first keys)))
    (setf (other-keys page) (remove (selected-key page) keys :test #'equal))))
(defmethod perform ((page interface-page) (verb (eql :outward)) arg)
  (declare (ignore arg))
  (let ((parent (b:control-parent (selected-control page)))) (when parent (setf (other-keys page) nil) (choose-control page (b:control-key parent)))))
(defmethod perform ((page interface-page) (verb (eql :inward)) arg)
  (declare (ignore arg))
  (let ((child (first (b:control-children (selected-control page))))) (when child (setf (other-keys page) nil) (choose-control page (b:control-key child)))))
(defmethod perform ((page interface-page) (verb (eql :beside)) arg)
  (declare (ignore arg))
  (let ((parent (b:control-parent (selected-control page)))) (when parent (choose-controls page (b:control-children parent)))))
(defmethod perform ((page interface-page) (verb (eql :alike)) arg)
  (declare (ignore arg))
  (let* ((control (selected-control page)) (operator (and (typep control 'b:call) (b:call-operator control))))
    (when operator (choose-controls page (remove-if-not (lambda (other) (and (typep other 'b:call) (equal operator (b:call-operator other)))) (b:controls (page-design page)))))))
(defmethod perform ((page interface-page) (verb (eql :mode)) mode) (setf (page-mode page) mode (style-state page) :normal) (ui:scroll-to page "design-rail-interface-right" 0))
(defmethod perform ((page interface-page) (verb (eql :scope)) scope) (setf (style-scope page) scope))
(defmethod perform ((page interface-page) (verb (eql :state)) state) (setf (style-state page) state))
(defmethod perform ((page interface-page) (verb (eql :css)) change)
  (apply-style page (first change) (string-downcase (princ-to-string (second change)))))
(defmethod perform ((page interface-page) (verb (eql :swatch)) color) (apply-style page :background-color color))

(defmethod perform ((page interface-page) (verb (eql :prop)) change)
  (destructuring-bind (property value) change
    (let* ((control (selected-control page)) (text (if (stringp value) value (string-downcase (prin1-to-string value)))) (change (list property text)))
      (if (and (b:computed-property-p control property) (string/= text (b:property-text control property)))
          (ask page (title "Replace ~A with ~A?" (b:property-text control property) text) :replace (list property text))
          (perform page :replace change)))))

(defmethod perform ((page interface-page) (verb (eql :replace)) change)
  (destructuring-bind (property text) change
    (if (eq property :id) (edit-control page (selected-control page) :set-property :property property :value text)
        (edit-selected page :set-property :property property :value text))
    (when (and (eq property :id) (string/= "" text)) (setf (selected-key page) text))))

(defun insert-text (page destination text &optional before)
  (let ((known (control-keys page)))
    (edit-control page destination :insert :text text :before (and before (b:control-key before)))
    (let ((new (find-if-not (lambda (key) (member key known :test #'equal)) (control-keys page))))
      (when new (setf (selected-key page) new)))))

(defgeneric drop-place (control)
  (:method ((control b:control)) (if (b:control-parent control) (values (b:control-parent control) control) control))
  (:method ((control b:container)) control)
  (:method ((control b:pages)) control))

(defmethod perform ((page interface-page) (verb (eql :add)) operator)
  (multiple-value-bind (container before) (drop-place (selected-control page))
    (insert-text page container (b:new-control (page-design page) operator) before)))

(defmethod perform ((page interface-page) (verb (eql :drop)) drop)
  (destructuring-bind (key from) drop
    (let ((design (page-design page)) (name (subseq from (1+ (or (position-if (lambda (c) (find c "-/")) from :start 7) 6)))))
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
  (edit-selected page :group :operator (title "~A~(~A~)" (b:prefix (page-design page)) operator)))
(defmethod perform ((page interface-page) (verb (eql :delete)) arg)
  (declare (ignore arg))
  (let ((control (selected-control page)))
    (edit-selected page :remove)
    (setf (selected-key page) (b:control-key (b:control-parent control)))))

(defun drag-size (page drag &key width height)
  (destructuring-bind (kind x y &rest more) drag
    (declare (ignore more))
    (destructuring-bind (u v &rest size) (first (shown-outline page))
      (declare (ignore size))
      (multiple-value-bind (w down) (when width (guided page (max 8 (round (- x u))) u :width))
        (multiple-value-bind (h across) (when height (guided page (max 8 (round (- y v))) v :height))
          (setf (resize-gesture page) (list w h) (shown-guides page) (remove nil (list down across)))
          (when (eq kind :up)
            (setf (resize-gesture page) nil (shown-guides page) nil)
            (apply #'edit-control page (selected-control page) :resize (append (when w (list :width w)) (when h (list :height h))))))))))
(defmethod perform ((page interface-page) (verb (eql :resize)) drag) (drag-size page drag :width t :height t))
(defmethod perform ((page interface-page) (verb (eql :widen)) drag) (drag-size page drag :width t))
(defmethod perform ((page interface-page) (verb (eql :heighten)) drag) (drag-size page drag :height t))
(defmethod perform ((page interface-page) (verb (eql :space)) drag)
  (destructuring-bind (kind x y &rest more) drag
    (declare (ignore more))
    (destructuring-bind (a b &rest others) (remove nil (mapcar (lambda (child) (shown-place page child)) (b:control-children (selected-control page))))
      (declare (ignore others))
      (let* ((down (stacked-p a b)) (start (if down (+ (second a) (fourth a)) (+ (first a) (third a)))) (gap (max 0 (round (- (if down y x) start)))))
        (setf (shown-guides page) (list (if down (list (first a) start (third a) gap) (list start (second a) gap (fourth a)))))
        (when (eq kind :up)
          (setf (shown-guides page) nil)
          (edit-control page (selected-control page) :set-property :property :gap :value (princ-to-string gap)))))))
(defmethod perform ((page interface-page) (verb (eql :nudge)) change)
  (let ((outline (first (shown-outline page))))
    (when outline
      (destructuring-bind (width height) change
        (apply #'edit-control page (selected-control page) :resize
               (append (when width (list :width (max 8 (round (+ width (third outline)))))) (when height (list :height (max 8 (round (+ height (fourth outline))))))))))))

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
  (let* ((shift (member :shift (ui:modifiers (page-app page))))
         (verb (cond (command (case code (6 '(:copy)) (25 '(:paste)) (4 '(:beside))))
                     (shift (case code (79 '(:nudge (8 nil))) (80 '(:nudge (-8 nil))) (81 '(:nudge (nil 8))) (82 '(:nudge (nil -8)))))
                     (t (case code ((82 80) '(:shift -1)) ((81 79) '(:shift 1)) ((76 42) '(:delete)) (41 '(:outward)) (40 '(:inward)))))))
    (when (and verb (page-design page))
      (act page (first verb) (second verb))
      t)))
