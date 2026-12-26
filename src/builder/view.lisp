(in-package #:lisp-graphics/builder)

(defclass design ()
  ((text :initarg :text :reader design-text)
   (class :initarg :class :reader design-class)
   (method :initarg :method :reader design-method)
   (package :initarg :package :reader design-package)
   (root :initform nil :reader design-root)
   (sheet :initform nil :reader design-sheet)
   (rules :initform nil :reader design-rules)
   (function)))

(defclass control ()
  ((design :initarg :design :reader control-design)
   (form :initarg :form :reader control-form)
   (parent :initarg :parent :initform nil :reader control-parent)
   (index :initarg :index :initform 0 :reader control-index)
   (children :initform nil :accessor control-children)))
(defclass block-control (control) ())
(defclass call (control)
  ((operator :initarg :operator :reader call-operator)
   (positional :reader call-positional)
   (keywords :reader call-keywords)))
(defclass container (call) ((items :reader container-items)))

(defmethod print-object ((control control) stream)
  (print-unreadable-object (control stream :type t) (write-string (control-key control) stream)))

(defun source-of (control) (design-text (control-design control)))
(defgeneric control-text (control)
  (:method ((control control)) (source:form-text (source-of control) (control-form control))))

;;; Reading

(defun view-classes (text)
  (loop for definition in (source:definitions text)
        for (name parameters) = (source:definition-signature definition)
        when (and (equal "defmethod" (source:definition-operator definition)) (equal "view" name)
                  (consp parameters) (stringp (first parameters)) (string/= "t" (first parameters))
                  (let ((parameters (find-if (lambda (form) (typep form 'source:list-form)) (source:form-items (source:definition-form definition)))))
                    (= 1 (length (source:active-items text (source:form-items parameters))))))
          collect (first parameters)))

(defun package-of (text &optional (end (length text)))
  (loop with name = nil for form in (source:read-tree text :partial t)
        while (< (source:form-start form) end)
        when (equal "in-package" (source:head text form))
          do (setf name (source:token text (second (source:form-items form))))
        finally (return name)))

(defun find-operator (text form package)
  (let* ((first (first (source:form-items form))) (*package* (or package (find-package :lisp-graphics/builder)))
         (name (and (typep first 'source:atom-form) (string-upcase (source:form-text text first))))
         (colon (and name (position #\: name))))
    (when name
      (let ((home (if colon (find-package (subseq name 0 colon)) *package*)))
        (when home (find-symbol (string-left-trim ":" (subseq name (or colon 0))) home))))))

(defun lambda-list-of (symbol)
  #+sbcl (sb-introspect:function-lambda-list symbol)
  #-sbcl (nth-value 2 (function-lambda-expression (fdefinition symbol))))

(defun constructor-p (symbol)
  (and symbol (fboundp symbol) (not (macro-function symbol)) (not (special-operator-p symbol))
       (or (eq :external (nth-value 1 (find-symbol (string symbol) :lisp-graphics/ui)))
           (and (find-class symbol nil) (subtypep symbol 'w:node))
           (get symbol 'control))))

(defgeneric read-control (operator design form parent index)
  (:method (operator design form parent index)
    (if (constructor-p operator)
        (make-instance (control-class operator) :operator operator :design design :form form :parent parent :index index)
        (make-instance 'block-control :design design :form form :parent parent :index index))))

(defgeneric control-class (operator)
  (:method (operator) (declare (ignore operator)) 'call)
  (:method ((operator (eql 'ui:row))) 'container)
  (:method ((operator (eql 'ui:column))) 'container))

(defun read-form (design form parent index)
  (read-control (and (typep form 'source:list-form)
                     (find-operator (design-text design) form (find-package (string-upcase (design-package design)))))
                design form parent index))

(defmethod initialize-instance :after ((control call) &key)
  (let* ((lambda-list (lambda-list-of (call-operator control)))
         (key (or (position '&key lambda-list) (length lambda-list))))
    (with-slots (positional keywords) control
      (setf positional (mapcar #'parameter-name (remove '&optional (subseq lambda-list 0 key)))
            keywords (mapcar #'parameter-name (remove '&allow-other-keys (nthcdr (1+ key) lambda-list)))))))

(defun parameter-name (parameter)
  (let ((name (if (consp parameter) (first parameter) parameter)))
    (intern (string (if (consp name) (first name) name)) :keyword)))

(defmethod initialize-instance :after ((control container) &key)
  (let* ((text (source-of control)) (list (second (source:active-items text (source:form-items (control-form control))))))
    (with-slots (items children) control
      (setf items (when (equal "list" (and list (source:head text list))) list)
            children (loop for form in (if items (rest (source:active-items text (source:form-items items)))
                                           (when list (list list)))
                           for i from 0 collect (read-form (control-design control) form control i))))))

(defun read-design (text class)
  (let ((definition (or (source:definition text (list "view" (list class))) (error "No view for ~A in this file" class))))
    (make-instance 'design :text text :class class :method (source:definition-form definition)
                           :package (or (package-of text (source:definition-start definition)) "cl-user"))))

(defmethod initialize-instance :after ((design design) &key)
  (with-slots (text method root sheet rules) design
    (setf root (read-form design (car (last (source:form-items method))) nil 0)
          sheet (find-sheet design)
          rules (when sheet
                  (loop for form in (rest (source:active-items text (source:form-items sheet)))
                        when (typep form 'source:prefixed-form)
                          collect (make-instance 'rule :design design :text text :form (first (source:form-items form))))))))

(defun controls (design)
  (labels ((visit (control) (cons control (mapcan #'visit (control-children control)))))
    (visit (design-root design))))

(defun find-control (design key)
  (find key (controls design) :key #'control-key :test #'equal))

;;; Properties

(defgeneric properties (control)
  (:method ((control control)) nil)
  (:method ((control call)) (append (call-positional control) (call-keywords control)))
  (:method ((control container)) (remove :children (call-next-method))))

(defgeneric property-form (control property)
  (:method ((control control) property) (declare (ignore property)) nil)
  (:method ((control call) property)
    (let* ((text (source-of control)) (items (rest (source:active-items text (source:form-items (control-form control)))))
           (at (position property (call-positional control))))
      (if at (nth at items)
          (source:option text (nthcdr (length (call-positional control)) items) (format nil ":~A" property))))))

(defun literal-text (text form)
  (typecase form
    (null nil)
    (source:string-form (source:contents text form))
    (source:atom-form (string-left-trim ":" (string-downcase (source:form-text text form))))
    (t (source:form-text text form))))

(defun property-text (control property)
  (literal-text (source-of control) (property-form control property)))

(defun computed-property-p (control property)
  (let ((form (property-form control property)))
    (and form
         (not (typep form 'source:string-form))
         (not (and (typep form 'source:atom-form)
                   (let ((c (char (source:form-text (source-of control) form) 0))) (or (digit-char-p c) (find c ":-"))))))))

(defparameter *arguments*
  '((:type (member :start :center :end :stretch) :align) (:type (member :start :center :end) :justify)
    (:type :length :width :height :gap :padding :row-height) (:type boolean :disabled :on :many :opened)
    (:type (member :row :column) :direction) (:type (member :linear :nearest) :sampling) (:type :color :foreground :background)))
(defgeneric describe-argument (control property)
  (:documentation "What PROPERTY of CONTROL can be, as UI:PROPERTIES describes it.")
  (:method ((control call) property)
    (let ((operator (call-operator control)))
      (or (when (and (find-class operator nil) (subtypep operator 'w:node)) (find property (ui:properties operator) :key (lambda (p) (getf p :name)) :test #'string=))
          (loop for (nil type . names) in *arguments* when (member property names)
                return (list :name property :type type :choices (when (and (consp type) (eq 'member (first type))) (rest type))))
          (list :name property :type t)))))
(defun literal-value (description text)
  (let ((choices (getf description :choices)))
    (cond ((null text) nil) (choices (or (find text choices :test #'string-equal) text))
          ((eq 'boolean (getf description :type)) (not (equal text "nil")))
          ((and (plusp (length text)) (every #'digit-char-p text)) (parse-integer text))
          (t text))))

(defgeneric control-key (control)
  (:method ((control control))
    (if (control-parent control)
        (format nil "~A.~D" (control-key (control-parent control)) (control-index control)) "view"))
  (:method ((control call))
    (if (typep (property-form control :id) 'source:string-form) (property-text control :id) (call-next-method))))

(defgeneric control-label (control)
  (:method ((control block-control))
    (let ((text (control-text control))) (subseq text 0 (min 24 (or (position #\Newline text) (length text))))))
  (:method ((control call))
    (format nil "~(~A~)~@[  ~A~]" (call-operator control)
            (or (property-text control :id)
                (find-if #'identity (mapcar (lambda (p) (property-text control p)) '(:text :label :class)))))))

(defgeneric event-property (control)
  (:method ((control control)) nil)
  (:method ((control call)) (find-if (lambda (property) (uiop:string-prefix-p "ON-" property)) (properties control))))

(defun readable (text)
  (unless (= 1 (length (source:read-tree text))) (error "~S is not one Lisp form" text))
  text)

(defgeneric value-text (property text old)
  (:method (property text old)
    (declare (ignore property))
    (if (or (typep old 'source:string-form)
            (and (null old) (not (or (digit-char-p (char text 0)) (find (char text 0) "-:('*#")))))
        (prin1-to-string text) (readable text)))
  (:method ((property (eql :id)) text old) (declare (ignore old)) (prin1-to-string text))
  (:method ((property (eql :class)) text old) (declare (ignore old)) (prin1-to-string text))
  (:method ((property (eql :text)) text old) (declare (ignore old)) (prin1-to-string text))
  (:method ((property (eql :label)) text old) (declare (ignore old)) (prin1-to-string text))
  (:method ((property (eql :width)) text old) (declare (ignore old)) (size-text text))
  (:method ((property (eql :height)) text old) (declare (ignore old)) (size-text text))
  (:method ((property (eql :align)) text old)
    (declare (ignore old)) (choice-text text '("start" "center" "end" "stretch")))
  (:method ((property (eql :justify)) text old)
    (declare (ignore old)) (choice-text text '("start" "center" "end")))
  (:method ((property (eql :on-activate)) text old) (declare (ignore old)) (keyword-text text))
  (:method ((property (eql :on-commit)) text old) (declare (ignore old)) (keyword-text text)))

(defun keyword-text (text)
  (let ((name (string-left-trim ":" (string-downcase text))))
    (unless (and (plusp (length name)) (every (lambda (c) (or (alphanumericp c) (find c "-_/"))) name))
      (error "~S cannot name an action" text))
    (format nil ":~A" name)))
(defun choice-text (text choices)
  (if (member text choices :test #'string-equal) (keyword-text text) (error "Choose ~{~A~^, ~}" choices)))
(defun size-text (text)
  (cond ((string-equal "grow" (string-left-trim ":" text)) ":grow")
        ((every #'digit-char-p text) text)
        (t (readable text))))

;;; Editing

(defgeneric set-property (control property text)
  (:method ((control call) property text)
    (let* ((source (source-of control)) (old (property-form control property))
           (value (unless (equal "" text) (value-text property text old))))
      (cond ((not (member property (call-positional control)))
             (source:set-option source (control-form control) (format nil "~(~S~)" property) value
                                :start (1+ (length (call-positional control)))))
            (value (source:replace-form source old value))
            (t (source:replace-form source old "\"\""))))))

(defmethod set-property :around ((control call) (property (eql :id)) text)
  (let ((old (property-text control :id)) (design (control-design control)))
    (when (and (string/= text (or old "")) (find-control design text)) (error "~A is already used" text))
    (let ((after (call-next-method)))
      (if (and old (string/= "" text)) (rename-selector after (design-class design) old text) after))))

(defun rename-selector (text class old new)
  (let ((design (read-design text class)) (old (format nil "#~A" old)))
    (dolist (rule (reverse (design-rules design)) text)
      (let* ((selector (rule-selector rule)) (at (search old selector)) (end (and at (+ at (length old)))))
        (when (and at (or (= end (length selector)) (find (char selector end) ".:#, ")))
          (setf text (source:replace-form text (first (source:form-items (rule-form rule)))
                                          (format nil "\"~A#~A~A\"" (subseq selector 0 at) new (subseq selector end)))))))))

(defun list-of (container)
  (or (container-items container)
      (error "This row's contents are computed. Edit them as code.")))

(defgeneric insert-control (container text &optional before)
  (:method ((control control) text &optional before)
    (declare (ignore before))
    (if (control-parent control) (insert-control (control-parent control) text control) (error "Choose a row or column")))
  (:method ((container container) text &optional before)
    (let ((source (source-of container)))
      (if before (source:insert-before source (control-form before) text)
          (source:insert-item source (list-of container) text)))))

(defgeneric remove-control (control)
  (:method ((control control))
    (unless (typep (control-parent control) 'container) (error "The outermost control is required"))
    (source:remove-item (source-of control) (list-of (control-parent control)) (control-form control))))

(defun inside-p (control other)
  (loop for c = control then (control-parent c) while c thereis (equal (control-key c) (control-key other))))

(defun move-control (control destination &optional before)
  (when (inside-p destination control) (error "A control cannot move inside itself"))
  (let* ((form (control-form control)) (start (source:form-start form)) (source (source-of control))
         (owner (source:form-start (list-of (control-parent control))))
         (at (if before (source:form-start (control-form before)) (1- (source:form-end (list-of destination)))))
         (after (insert-control destination (copy-control control) before))
         (grown (- (length after) (length source))))
    (flet ((moved (offset) (if (>= offset at) (+ offset grown) offset)))
      (source:remove-item after (source:form-at after (moved owner)) (source:form-at after (moved start))))))

(defun copy-control (control)
  (source:outdent (source-of control) (control-form control)))

(defun fresh-ids (design text)
  (let ((used (mapcar #'control-key (controls design))))
    (labels ((ids (forms)
               (loop for form in forms
                     when (typep form 'source:list-form)
                       append (let ((id (source:option text (source:form-items form) ":id")))
                                (when (typep id 'source:string-form) (list id)))
                     when (equal "list-view" (source:head text form)) append (list (second (source:form-items form)))
                     append (ids (source:form-items form)))))
      (dolist (form (sort (ids (source:read-tree text)) #'> :key #'source:form-start) text)
        (let ((id (source:contents text form)))
          (when (member id used :test #'equal)
            (let ((new (fresh-id id used)))
              (push new used)
              (setf text (replace-word (source:replace-form text form (prin1-to-string new))
                                       (format nil ":~A " id) (format nil ":~A " new))))))))))

(defun replace-word (text old new)
  (let ((at (search old text))) (if at (source:splice text at (+ at (length old)) new) text)))

(defun fresh-id (id used)
  (let ((base (string-right-trim "0123456789" id)))
    (loop for i from 1 for new = (format nil "~A~:[-~;~]~D" base (uiop:string-suffix-p base "-") i)
          unless (member new used :test #'equal) return new)))

(defun group-control (control operator)
  (source:replace-form (source-of control) (control-form control)
                       (format nil "(~A (list ~A) :gap 6)" operator (copy-control control))))

;;; Styles

(defclass rule ()
  ((design :initarg :design :reader rule-design)
   (text :initarg :text :reader rule-text)
   (form :initarg :form :reader rule-form)))
(defun rule-selector (rule) (source:contents (rule-text rule) (first (source:form-items (rule-form rule)))))
(defun rule-value (rule property)
  (when rule (literal-text (rule-text rule) (source:option (rule-text rule) (rest (source:form-items (rule-form rule)))
                                                           (format nil ":~A" property)))))
(defun find-rule (design selector)
  (find selector (design-rules design) :key #'rule-selector :test #'equal :from-end t))

(defun sheet-name (design) (and (typep (design-root design) 'call) (property-text (design-root design) :stylesheet)))

(defun find-sheet (design)
  (let* ((text (design-text design)) (name (sheet-name design)) (definition (and name (source:definition text name)))
         (value (and definition (third (source:form-items (source:definition-form definition))))))
    (when (and value (equal "stylesheet" (source:head text value))) value)))

(defun checked-value (property text)
  (let ((value (if (every #'digit-char-p text) (parse-integer text) text)))
    (style:stylesheet (list "*" property value))
    (prin1-to-string value)))

(defun with-sheet (design)
  (cond ((design-sheet design) design)
        ((sheet-name design) (error "~A is not a stylesheet in this file. Edit it as code." (sheet-name design)))
        (t (let* ((class (design-class design)) (name (if (equal class "main") "*styles*" (format nil "*~A-styles*" class)))
                  (text (set-property (design-root design) :stylesheet name))
                  (at (source:form-start (design-method design))))
             (read-design (source:splice text at at (format nil "(defparameter ~A (ui:stylesheet))~%~%" name)) class)))))

(defun set-rule (design selector property text)
  (let* ((value (unless (equal "" text) (checked-value property text))) (design (with-sheet design))
         (source (design-text design)) (rule (find-rule design selector)) (key (format nil "~(~S~)" property)))
    (cond ((null rule) (if value (source:insert-item source (design-sheet design) (format nil "'(~S ~A ~A)" selector key value))
                           source))
          ((or value (< 3 (length (source:form-items (rule-form rule)))))
           (source:set-option source (rule-form rule) key value :start 1))
          (t (source:remove-item source (design-sheet design) (rule-form rule))))))

(defun inline-form (control)
  (let ((form (property-form control :style)))
    (typecase form
      (source:prefixed-form (first (source:form-items form)))
      (source:list-form form))))
(defun inline-value (control property)
  (let ((form (inline-form control)) (text (source-of control)))
    (when form (literal-text text (source:option text (source:form-items form) (format nil ":~A" property))))))
(defun set-inline (control property text)
  (let ((form (inline-form control)) (key (format nil "~(~S~)" property))
        (value (unless (equal "" text) (checked-value property text))))
    (cond (form (source:set-option (source-of control) form key value
                                   :start (if (equal "list" (source:head (source-of control) form)) 1 0)))
          (value (source:set-option (source-of control) (control-form control) ":style" (format nil "'(~A ~A)" key value)
                                    :start (1+ (length (call-positional control)))))
          (t (source-of control)))))

;;; Drawing the component itself

(defvar *marks* nil)
(defmacro with-marks ((table) &body body) `(let ((*marks* ,table)) ,@body))

(defgeneric mark (value index)
  (:method (value index) (declare (ignore index)) value)
  (:method ((value w:node) index) (when *marks* (setf (gethash (w:node-origin value) *marks*) index)) value)
  (:method ((value cons) index) (dolist (item value value) (mark item index))))

(defun marked-text (design)
  (let* ((method (design-method design)) (start (source:form-start method)) (text (design-text design))
         (places (loop for control in (controls design) for i from 0 for form = (control-form control)
                       collect (list (source:form-start form) 1 "(lisp-graphics/builder::mark ")
                       collect (list (source:form-end form) 0 (format nil " ~D)" i)))))
    (with-output-to-string (out)
      (loop with at = start
            for (place nil insert) in (stable-sort places (lambda (a b) (or (< (first a) (first b))
                                                                           (and (= (first a) (first b)) (< (second a) (second b))))))
            do (write-string text out :start at :end place) (write-string insert out) (setf at place)
            finally (write-string text out :start at :end (source:form-end method))))))

(defun view-function (design)
  (let ((*package* (or (find-package (string-upcase (design-package design)))
                       (error "~A is not loaded yet" (design-package design)))))
    (destructuring-bind (name ((self class)) . body) (rest (read-from-string (marked-text design)))
      (declare (ignore name class))
      (source:compile-form `(lambda (,self) ,@body)))))

(defgeneric draw-view (design component)
  (:method ((design design) component)
    (unless (slot-boundp design 'function) (setf (slot-value design 'function) (view-function design)))
    (funcall (slot-value design 'function) component)))

(defun control-of (design table node)
  (let ((index (gethash (w:node-origin node) table)))
    (when index (nth index (controls design)))))

;;; What can be added

(defvar *palette* nil)
(defun register-control (operator text)
  (setf (get operator 'control) t
        *palette* (append (remove operator *palette* :key #'car) (list (cons operator text))))
  operator)

(defun prefix (design)
  (let* ((text (design-text design))
         (form (first (source:form-items (control-form (design-root design)))))
         (name (if form (source:form-text text form) "")) (colon (position #\: name)))
    (if colon (subseq name 0 (1+ colon)) "ui:")))

(defun widget-classes (class)
  (loop for child in (#+sbcl sb-mop:class-direct-subclasses #-sbcl closer-mop:class-direct-subclasses class)
        append (cons child (widget-classes child))))

(defun palette (package)
  (append *palette*
          (loop for class in (widget-classes (find-class 'w:node)) for name = (class-name class)
                unless (uiop:string-prefix-p "LISP-GRAPHICS/" (package-name (symbol-package name)))
                  collect (cons name (let ((*package* (or package *package*)) (*print-case* :downcase))
                                       (format nil "(~S :id ~S :w :grow :h 40)" name (string-downcase name)))))))

(defun new-control (design operator)
  (let ((text (cdr (assoc operator (palette (find-package (string-upcase (design-package design))))))))
    (unless text (error "No control named ~A" operator))
    (unless (equal "ui:" (prefix design))
      (loop for at = (search "ui:" text) while at do (setf text (source:splice text at (+ at 3) (prefix design)))))
    (fresh-ids design text)))

(loop for (operator text) in
      '((ui:label "(ui:label \"Label\" :height 24)")
        (ui:button "(ui:button \"Button\" :id \"button-1\" :on-activate :button-1 :height 34)")
        (ui:text-field "(ui:text-field \"\" :id \"field-1\" :on-commit :field-1 :height 34)")
        (ui:row "(ui:row (list) :gap 6 :height 48)")
        (ui:column "(ui:column (list) :gap 6 :height 96)")
        (ui:list-view "(ui:list-view \"list-1\" 3 28 (lambda (i) (ui:label (format nil \"Row ~D\" (1+ i)))) :height 96)"))
      do (register-control operator text))
