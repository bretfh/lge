(in-package #:lisp-graphics/studio/native)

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
    (let* ((control (selected-control page)) (old (unless (b:computed-property-p control property) (b:property-text control property))))
      (if (eq property :id) (edit-control page control :set-property :property property :value text)
          (edit-selected page :set-property :property property :value text))
      (when (and (eq property :id) (string/= "" text)) (setf (selected-key page) text))
      (check-rename-uses page (string-downcase property) old text))))

(defun insert-text (page destination text &optional before)
  (let ((known (control-keys page)))
    (edit-control page destination :insert :text text :before (and before (b:control-key before)))
    (let ((new (find-if-not (lambda (key) (member key known :test #'equal)) (control-keys page))))
      (when new (setf (selected-key page) new)))))

(defgeneric drop-place (control)
  (:method ((control b:control)) (if (b:control-parent control) (values (b:control-parent control) control) control))
  (:method ((control b:container)) control)
  (:method ((control b:pages)) control))

(defmethod perform ((page interface-page) (verb (eql :grid)) arg)
  (declare (ignore arg))
  (setf (design-grid page) (not (design-grid page))))

(defun drop-key (id)
  (when (stringp id)
    (loop for prefix in '("design-tree/" "design-pick-")
          when (uiop:string-prefix-p prefix id) return (subseq id (length prefix)))))

(defun drop-preview (page)
  (let ((from (ui:pressed page)))
    (when (and from (or (uiop:string-prefix-p "design-add-" from) (drop-key from)))
      (let* ((key (drop-key (ui:hovered page)))
               (control (and key (b:find-control (page-design page) key))))
          (when (and control (not (equal key (drop-key from))))
            (multiple-value-bind (parent before) (drop-place control)
              (let* ((bounds (shown-place page parent))
                     (places (remove nil (mapcar (lambda (child) (shown-place page child)) (b:control-children parent))))
                     (next (when before (shown-place page before))) (previous (car (last places)))
                     (vertical (if (rest places) (stacked-p (first places) (second places))
                                   (not (and (typep parent 'b:call) (eq 'ui:row (b:call-operator parent)))))))
                (when bounds
                  (destructuring-bind (a b w h) (or next previous bounds)
                    (values bounds
                            (if vertical (list a (+ b (if (or next (not previous)) 0 h) -1) w 3)
                                (list (+ a (if (or next (not previous)) 0 w) -1) b 3 h))
                            (b:control-key parent)))))))))))

(defun paint-drop-place (page surface)
  (multiple-value-bind (bounds line) (drop-preview page)
    (when bounds
      (destructuring-bind (x y width height) bounds
        (p:rect surface (+ 2 x) (+ 2 y) (- width 4) (- height 4) (ui:ink :outline) 0 2))
      (destructuring-bind (x y width height) line
        (p:rect surface x y width height (ui:ink :outline))
        (p:circle surface x y 4 (ui:ink :outline))))))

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

(defmethod perform :around ((page interface-page) verb arg)
  (if (member verb '(:resize :widen :heighten :space :track))
      (let ((kind (first arg)))
        (when (eq kind :down) (setf (drag-choice page) (page-choice page)))
        (when (drag-choice page)
          (unless (same-choice-p (drag-choice page) (page-choice page))
            (clear-handles page)
            (error "Selection changed. Drag cancelled."))
          (unwind-protect (call-next-method)
            (when (eq kind :up) (clear-handles page)))))
      (call-next-method)))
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

(defmethod page-key ((page interface-page) code command)
  (when (and (= code 41) (drag-choice page))
    (clear-handles page)
    (core:invalidate page)
    (return-from page-key t))
  (let* ((shift (member :shift (ui:modifiers (page-app page))))
         (verb (cond (command (case code (6 '(:copy)) (25 '(:paste)) (4 '(:beside))))
                     (shift (case code (79 '(:nudge (8 nil))) (80 '(:nudge (-8 nil))) (81 '(:nudge (nil 8))) (82 '(:nudge (nil -8)))))
                     (t (case code ((82 80) '(:shift -1)) ((81 79) '(:shift 1)) ((76 42) '(:delete)) (41 '(:outward)) (40 '(:inward)))))))
    (when (and verb (page-design page))
      (act page (first verb) (second verb))
      t)))

(defun data-argument (control)
  (when (typep control 'b:call)
    (case (b:call-operator control)
      (ui:check :on)
      ((ui:slider ui:number-field) :value)
      (otherwise (find-if (lambda (key) (member key (b:properties control))) '(:text :label :title :items :value :on :selected))))))

(defun sample-design (page)
  (let* ((design (page-design page)) (control (selected-control page)) (key (data-argument control))
         (sample (design-sample page)))
    (cond
      ((or (not (eq (page-mode page) :data)) (not sample) (not key)) design)
      ((eq sample :disabled)
       (if (member :disabled (b:properties control))
           (b:read-design (b:set-property control :disabled "(not nil)") (b:design-class design))
           design))
      ((member key '(:text :label :title))
       (let ((text (ecase sample
                     (:empty "") (:loading "Loading...") (:invalid "Enter a valid value")
                     (:full "Ready") (:long "Alle offenen Dokumente speichern und den Editor beenden"))))
         (b:read-design (b:set-property control key text) (b:design-class design))))
      (t design))))

(defun binding-value (page slot)
  (let* ((component (shown-component page))
         (class (class-of component))
         (name (find slot (closer-mop:class-slots class) :key #'closer-mop:slot-definition-name :test #'string-equal))
         (symbol (when name (closer-mop:slot-definition-name name))))
    (when (and symbol (slot-boundp component symbol)) (values (slot-value component symbol) t))))

(defun slot-conversions (page slot key)
  (multiple-value-bind (value known) (binding-value page slot)
    (when known
      (cond ((member key '(:text :label :title)) (if (typep value 'sequence) '(:text :count) '(:text)))
            ((eq key :items) (when (typep value 'sequence) '(:direct)))
            ((eq key :on) (when (typep value 'boolean) '(:direct)))
            ((eq key :value) (when (realp value) '(:direct)))
            (t '(:direct))))))

(defgeneric write-options (operator value)
  (:method (operator value) (declare (ignore operator value)) nil)
  (:method ((operator (eql 'ui:check)) value) (declare (ignore value)) '((:boolean "On toggle")))
  (:method ((operator (eql 'ui:text-field)) (value string)) '((:text "On Enter") (:required "Trim, require text")))
  (:method ((operator (eql 'ui:slider)) (value real)) '((:drag "While dragging") (:release "On release")))
  (:method ((operator (eql 'ui:number-field)) (value integer)) '((:integer "Whole numbers only"))))

(defun binding-fields (page control key slot i options)
  (let ((writes (write-options (b:call-operator control) (binding-value page slot))))
    (append
     (list (studio-section slot "Read")
           (apply #'db-row
                  (loop for op in options collect
                        (db-button (title "bind-~D-~(~A~)" i op)
                                   (ecase op (:text "As text") (:count "Count") (:direct "Use value"))
                                   :bind-request (list key slot op)))))
     (when writes
       (list (studio-text "Read and write" "strong")
             (apply #'db-row
                    (loop for (mode label) in writes collect
                          (db-button (title "write-~D-~(~A~)" i mode) label :write-request (list slot mode label)))))))))

(defmethod perform ((page interface-page) (verb (eql :write-request)) request)
  (destructuring-bind (slot mode label) request
    (let* ((designer (page-designer page)) (id (selected-key page))
           (edit (studio:bind-input (designer-project designer) (designer-window designer) id slot mode :preview t)))
      (ask page (title "Read ~A from ~A and add a handler to write it back? ~A." id slot label) :write-input edit))))

(defmethod perform ((page interface-page) (verb (eql :write-input)) edit)
  (apply-edit (page-designer page) edit))

(defun data-fields (page control)
  (when (and (typep control 'b:call) (eq 'ui:list-view (b:call-operator control)))
    (return-from data-fields (list-binding-fields page control)))
  (let* ((key (data-argument control)) (slots (b:binding-slots (page-design page)))
         (sample (design-sample page)) (text (member key '(:label :text :title))))
    (append
     (when text
       (list (studio-section "Preview" "View only")
             (apply #'db-row (loop for (id value label) in '(("actual" nil "Actual") ("empty" :empty "Empty") ("full" :full "Full"))
                                  collect (mode-button (title "sample-~A" id) label :sample value sample)))
             (apply #'db-row (loop for value in '(:loading :invalid :long)
                                  collect (mode-button (title "sample-~(~A~)" value) (string-capitalize value) :sample value sample)))))
     (when (and text (member :disabled (b:properties control)))
       (list (mode-button "sample-disabled" "Disabled" :sample :disabled sample)))
     (when (and text (eq sample :long))
       (list (studio-copy "If the label clips, adjust its width in Layout.")))
     (if (not key) (list (studio-copy "Select a label, button or value control to bind data."))
         (append
          (list (studio-section "Data source" (property-caption key))
                (studio-copy (or (b:property-text control key) "No value"))
                (studio-copy "Read follows the slot on redraw. Read and write also adds an event handler."))
          (event-fields page control)
          (if slots
              (loop for slot in slots for i from 0 for options = (slot-conversions page slot key)
                    when options append (binding-fields page control key slot i options))
              (list (studio-copy "Declare a slot on this class in its source file to bind a value."))))))))

(defmethod perform ((page interface-page) (verb (eql :sample)) sample)
  (setf (design-sample page) sample (shown-tree page) nil))

(defmethod perform ((page interface-page) (verb (eql :bind-request)) change)
  (destructuring-bind (key slot conversion) change
    (ask page (title "Replace ~A with the ~A slot (~(~A~))? The control will read it each time it is drawn."
                     (property-caption key) slot conversion) :bind-data change)))

(defmethod perform ((page interface-page) (verb (eql :bind-data)) change)
  (destructuring-bind (key slot conversion) change
    (edit-control page (selected-control page) :bind :property key :slot slot :conversion (string-downcase conversion))))

(defun row-slots (page)
  (loop for slot in (b:binding-slots (page-design page))
        for (value known) = (multiple-value-list (binding-value page slot))
        when (and known (typep value 'sequence) (not (stringp value))) collect (cons slot value)))

(defun bound-query (control)
  (let* ((text (b:design-text (b:control-design control))) (form (b:property-form control :build)))
    (when (equal "let*" (lisp-graphics/source:head text form))
      (let* ((bindings (second (lisp-graphics/source:form-items form)))
             (query (find "query" (lisp-graphics/source:form-items bindings) :test #'equal
                          :key (lambda (item) (lisp-graphics/source:head text item))))
             (value (and query (second (lisp-graphics/source:form-items query)))))
        (when (equal "slot-value" (lisp-graphics/source:head text value))
          (third (lisp-graphics/source:plain text value)))))))

(defun list-binding-fields (page control)
  (let* ((edits (row-slots page))
         (terms (remove-if-not (lambda (slot) (stringp (binding-value page slot))) (b:binding-slots (page-design page))))
         (filter (find (or (list-query page) (bound-query control)) terms :test #'equal))
         (term (when filter (binding-value page filter))))
    (append
     (list (studio-section "List data" (b:control-key control))
           (studio-copy "Read a list or vector from this view. Editable rows write text back on Enter."))
     (when terms
       (list (studio-section "Filter by text")
             (ui:choice (cons '(:all "All rows") (loop for name in terms collect (list name name)))
                        (or filter :all) :id "design-list-query" :on-change :list-query :width :grow)
             (studio-copy "Bind a text field to the same slot to search as the app runs.")))
     (if (not edits)
         (list (studio-copy "Declare a list or vector slot on this class to bind its rows."))
         (loop for (slot . values) in edits for index from 0
               for total = (length values)
               for count = (if term (count-if (lambda (row) (search term (princ-to-string row) :test #'char-equal)) values) total)
               append (list
                       (studio-section slot (title "~D of ~D" count total))
                       (db-row (db-button (title "rows-~D" index) "Read rows" :row-request (list slot :rows filter))
                               (db-button (title "editable-~D" index) "Edit rows" :row-request
                                          (list slot :editable-rows filter) :button :grow (not (every #'stringp values)))))))
     (list (db-button "list-source" "Edit row code" :source)))))

(defmethod perform ((page interface-page) (verb (eql :list-query)) slot)
  (setf (list-query page) slot))
(defmethod perform ((page interface-page) (verb (eql :row-request)) request)
  (destructuring-bind (slot mode query) request
    (let* ((designer (page-designer page))
           (edit (studio:bind-input (designer-project designer) (designer-window designer)
                                    (selected-key page) slot mode :query query :preview t)))
      (ask page (title "Replace the row builder with ~A rows from ~A~@[ filtered by ~A~]?"
                       (if (eq mode :editable-rows) "editable" "read-only") slot query) :write-input edit))))
