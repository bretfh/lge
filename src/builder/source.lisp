(in-package #:lisp-graphics/builder)

(defvar *preview* nil)
(defvar *class* "main-view")

(defun form-for (node design)
  (append (list 'ui:styled (widget-form node design) :name (getf node :id))
          (when (getf node :class) (list :class (getf node :class)))
          (when (eq node (getf design :root))
            (list :stylesheet (if *preview*
                                  (list 'apply '(function ui:stylesheet) (list 'quote (getf design :styles)))
                                  (styles-name *class*))))))

(defun widget-form (node design)
  "Construct a view as Lisp data. Only registered constructors contribute code."
  (let* ((kind (getf node :kind)) (id (getf node :id))
         (default (getf node :text ""))
         (text (if (and (getf design :bindings) (not *preview*))
                   (list 'text-of 'self id default) default))
         (dimensions (list :width (getf node :width) :height (getf node :height))))
    (case kind
      ((:row :column)
       (list* (if (eq kind :column) 'ui:column 'ui:row)
              (cons 'list (loop for c in (getf node :children) collect (form-for c design)))
              :gap (getf node :gap 0) :padding (getf node :padding 0)
              :align (getf node :align :stretch) :justify (getf node :justify :start) dimensions))
      (:label (list* 'ui:label text dimensions))
      ((:button :field)
       (let ((button (eq kind :button)))
         (list* (if button 'ui:button 'ui:text-field) text :id id
                (if button :on-activate :on-commit)
                (intern (string-upcase (getf node :action)) :keyword) dimensions)))
      (:picture (list* 'ui:picture (getf design :width) (getf design :height)
                       (if *preview* (list 'quote (composite design)) (art-name *class*)) dimensions))
      (t (funcall (car (getf *controls* kind)) node design)))))

(defun design-view (design)
  "Build the same view used by the generator from a validated design.
Registered constructor adapters are trusted Lisp, never loaded from the data file."
  (let ((*preview* t))
    (eval (form-for (getf (validate-design design) :root) design))))

(defun legacy-class-p (class) (equal class "main-view"))

(defun legacy-package (name)
  "Package of a view.lisp written before projects had their own names."
  (unless (and (control-id-p name) (alpha-char-p (char name 0)))
    (error "Use a lowercase project name starting with a letter"))
  (concatenate 'string "lge-project-" name))

(defun own-symbol (name) (intern (string-upcase name) :lisp-graphics/builder))
(defun styles-name (class)
  (own-symbol (if (legacy-class-p class) "*styles*" (format nil "*~A-styles*" class))))
(defun art-name (class)
  (own-symbol (if (legacy-class-p class) "*artwork*" (format nil "*~A-art*" class))))

(defun view-forms (design class)
  "The forms the designer owns, as (kind . text) in file order."
  (let* ((*class* class) (design (validate-design design))
         (form (form-for (getf design :root) design))
         (art (loop for k in '(:width :height :layers) collect k collect (getf design k)))
         (picture (or (getf design :layers) (legacy-class-p class))))
    (walk-controls design (lambda (n p d) (declare (ignore p d))
                            (when (eq :picture (getf n :kind)) (setf picture t))))
    (with-standard-io-syntax
      (let ((*package* (find-package :lisp-graphics/builder))
            (*print-readably* nil) (*print-pretty* t) (*print-case* :downcase)
            (*print-pprint-dispatch* (copy-pprint-dispatch))
            (*print-right-margin* 96))
        (set-pprint-dispatch '(eql ui:styled)
                             (lambda (out symbol) (declare (ignore symbol)) (write-string "ui:styled" out)) 10)
        (remove nil
                (list (cons :styles (format nil "(defparameter ~S~%  (ui:stylesheet~{~%   '~S~}))"
                                            (styles-name class) (getf design :styles)))
                      (when picture
                        (cons :art (format nil "(defparameter ~S~%  (ui:composite '~S))" (art-name class) art)))
                      (cons :view (format nil "(defmethod ui:view ((self ~(~A~)))~%  (declare (ignorable self))~%  ~S)"
                                          class form))))))))

(defun view-source (design package &optional (class "main-view"))
  "Write the stylesheet, artwork and UI:VIEW method as loadable Common Lisp."
  (format nil "(in-package #:~A)~%~{~%~A~%~}" package (mapcar #'cdr (view-forms design class))))

(defun view-symbols (class)
  (append
   (list (cons (string-upcase class) (own-symbol class)))
   (loop for sym in (list 'defparameter 'defmethod 'declare 'ignorable 'self
                          (styles-name class) (art-name class) 'text-of 'list 'ui:stylesheet 'ui:styled 'ui:view
                          'ui:row 'ui:column 'ui:label 'ui:picture 'ui:button 'ui:text-field 'ui:composite)
         collect (cons (if (eq (nth-value 1 (find-symbol (symbol-name sym) :lisp-graphics/ui)) :external)
                           (concatenate 'string "UI:" (symbol-name sym)) (symbol-name sym))
                       sym))))

(defun view-classes (source)
  "Names of the components in SOURCE with a UI:VIEW method, in file order."
  (loop for d in (source:definitions source) for (name params) = (source:definition-signature d)
        when (and (equal "defmethod" (source:definition-operator d)) (equal "view" name)
                  (consp params) (stringp (first params)) (not (equal "t" (first params))))
          collect (first params)))

(defun owned-forms (source class)
  "Ranges of the designer's forms as (kind start . end). Everything else in SOURCE belongs to the author."
  (loop for d in (source:definitions source)
        for kind = (cond ((equal (source:definition-signature d) (list "view" (list (string-downcase class)))) :view)
                         ((not (equal "defparameter" (source:definition-operator d))) nil)
                         ((string-equal (source:definition-name d) (symbol-name (styles-name class))) :styles)
                         ((string-equal (source:definition-name d) (symbol-name (art-name class))) :art))
        when kind collect (list* kind (source:definition-start d) (source:definition-end d))))

(defun unpack-widget (form)
  (destructuring-bind (wrapper call &rest style) form
    (assert (eq wrapper 'ui:styled))
    (let* ((id (getf style :name))
           (kind (ecase (first call)
                   (ui:row :row) (ui:column :column) (ui:label :label)
                   (ui:text-field :field) (ui:button :button) (ui:picture :picture)))
           (props (if (eq kind :picture) (nthcdr 4 call) (cddr call)))
           (value (second call)))
      (append (list :kind kind :id id :width (getf props :width) :height (getf props :height))
              (when (getf style :class) (list :class (getf style :class)))
              (case kind
                ((:row :column)
                 (list :gap (getf props :gap) :padding (getf props :padding)
                       :align (getf props :align) :justify (getf props :justify)
                       :children (mapcar #'unpack-widget (rest value))))
                (:picture nil)
                (otherwise
                 (append (list :text (if (stringp value) value (fourth value)))
                         (when (member kind '(:button :field))
                           (list :action (string-downcase (or (getf props :on-activate)
                                                              (getf props :on-commit))))))))))))

(defun read-owned (source class symbols &optional spans)
  (loop for (kind start . end) in (owned-forms source class)
        collect (cons kind (first (read-forms source symbols spans start end)))))

(defun read-view (source title &optional (class "main-view"))
  "Recover the editable constructor tree without evaluating project code.
Check the entire method before allowing a visual edit to replace any source."
  (let* ((symbols (view-symbols class)) (forms (read-owned source class symbols))
         (styles (cdr (assoc :styles forms))) (method (cdr (assoc :view forms)))
         (data (second (second (third (cdr (assoc :art forms)))))))
    (unless method (error "No view for ~A in this file" class))
    (let ((doc (validate-design
                (list :version 1 :name title :width (getf data :width 320) :height (getf data :height 180)
                      :layers (getf data :layers) :styles (mapcar #'second (rest (third styles)))
                      :root (unpack-widget (car (last method)))))))
      (labels ((matches ()
                 (let ((fresh (read-owned (view-source doc "check" class) class symbols)))
                   (loop for (kind . form) in forms always (equal form (cdr (assoc kind fresh)))))))
        (unless (matches)
          (setf (getf doc :bindings) t)
          (unless (matches)
            (error "This view has forms the designer cannot edit yet. Edit it as code."))))
      doc)))

(defun update-view (source design &optional (class "main-view"))
  "Patch the smallest changed expressions in SOURCE, keeping surrounding
comments and formatting. Reject unsupported changes before publication."
  (let* ((forms (view-forms design class)) (symbols (view-symbols class)) (ranges (owned-forms source class))
         (before (make-hash-table :test #'eq)) (at 0))
    (with-output-to-string (out)
      (loop for (kind start . end) in ranges for text = (cdr (assoc kind forms)) do
        (when (eq kind :view)
          (loop for (new . fresh) in forms unless (or (eq new :view) (assoc new ranges)) do
            (write-string source out :start at :end start)
            (format out "~A~%~%" fresh)
            (setf at start)))
        (when text
          (let* ((after (make-hash-table :test #'eq))
                 (old (first (read-forms source symbols before start end)))
                 (new (first (read-forms text symbols after))))
            (labels ((patchable (a b)
                       (or (equal a b) (and (gethash a before) (gethash b after))))
                     (edit (a b)
                       (unless (equal a b)
                         (if (and (consp a) (consp b) (= (length a) (length b))
                                  (every #'patchable a b))
                             (mapc #'edit a b)
                             (let ((left (gethash a before)) (right (gethash b after)))
                               (write-string source out :start at :end (car left))
                               (write-string text out :start (car right) :end (cdr right))
                               (setf at (cdr left)))))))
              (edit old new)))))
      (write-string source out :start at))))
