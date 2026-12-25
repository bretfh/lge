(in-package #:lisp-graphics/builder)

(defvar *preview* nil)

(defun form-for (node design)
  (append (list 'ui:styled (widget-form node design) :name (getf node :id))
          (when (getf node :class) (list :class (getf node :class)))
          (when (eq node (getf design :root))
            (list :stylesheet (if *preview*
                                  (list 'apply '(function ui:stylesheet) (list 'quote (getf design :styles)))
                                  '*styles*)))))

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
                       (if *preview* (list 'quote (composite design)) '*artwork*) dimensions))
      (t (funcall (car (getf *controls* kind)) node design)))))

(defun design-view (design)
  "Build the same view used by the generator from a validated design.
Registered constructor adapters are trusted Lisp, never loaded from the data file."
  (let ((*preview* t))
    (eval (form-for (getf (validate-design design) :root) design))))

(defun package-id (name)
  (unless (and (control-id-p name) (alpha-char-p (char name 0)))
    (error "Use a lowercase project name starting with a letter"))
  (concatenate 'string "lge-project-" name))

(defun view-source (design name)
  "Write the stylesheet, artwork and UI:VIEW method as loadable Common Lisp."
  (let* ((pkg (package-id name))
         (form (form-for (getf (validate-design design) :root) design))
         (art (loop for k in '(:width :height :layers) collect k collect (getf design k))))
    (with-standard-io-syntax
      (let ((*package* (find-package :lisp-graphics/builder))
            (*print-readably* nil) (*print-pretty* t) (*print-case* :downcase)
            (*print-pprint-dispatch* (copy-pprint-dispatch))
            (*print-right-margin* 96))
        (set-pprint-dispatch '(eql ui:styled)
                             (lambda (out symbol) (declare (ignore symbol)) (write-string "ui:styled" out)) 10)
        (format nil "(in-package :~A)~%~%~
                     (defparameter *styles*~%  (ui:stylesheet~{~%   '~S~}))~%~%~
                     (defparameter *artwork*~%  (ui:composite '~S))~%~%~
                     (defmethod ui:view ((self main-view))~%  (declare (ignorable self))~%  ~S)~%"
                pkg (getf design :styles) art form)))))

(defun view-symbols ()
  (loop for sym in '(in-package defparameter defmethod declare ignorable self main-view
                     *styles* *artwork* text-of list ui:stylesheet ui:styled ui:view
                     ui:row ui:column ui:label ui:picture ui:button ui:text-field ui:composite)
        collect (cons (if (eq (nth-value 1 (find-symbol (symbol-name sym) :lisp-graphics/ui)) :external)
                          (concatenate 'string "UI:" (symbol-name sym)) (symbol-name sym))
                      sym)))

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

(defun read-view (source name title)
  "Recover the editable constructor tree without evaluating project code.
Check the entire method before allowing a visual edit to replace any source."
  (let ((symbols (view-symbols)))
    (destructuring-bind (package styles art method) (read-forms source symbols)
      (declare (ignore package))
      (let* ((form (car (last method)))
             (data (second (second (third art))))
             (doc (validate-design
                   (list :version 1 :name title :width (getf data :width) :height (getf data :height)
                         :layers (getf data :layers) :styles (mapcar #'second (rest (third styles)))
                         :root (unpack-widget form)))))
        (labels ((matches ()
                   (equal (read-forms source symbols) (read-forms (view-source doc name) symbols))))
          (unless (matches)
            (setf (getf doc :bindings) t)
            (unless (matches)
              (error "Unsupported form in view.lisp. Keep custom methods in actions.lisp."))))
        doc))))

(defun update-view (source design name)
  "Patch the smallest changed expressions in SOURCE, keeping surrounding
comments and formatting. Reject unsupported changes before publication."
  (let* ((fresh (view-source design name))
         (before (make-hash-table :test #'eq)) (after (make-hash-table :test #'eq))
         (symbols (view-symbols))
         (old (read-forms source symbols before)) (new (read-forms fresh symbols after))
         (at 0))
    (with-output-to-string (out)
      (labels ((patchable (a b)
                 (or (equal a b) (and (gethash a before) (gethash b after))))
               (edit (a b)
                 (unless (equal a b)
                   (if (and (consp a) (consp b) (= (length a) (length b))
                            (every #'patchable a b))
                       (mapc #'edit a b)
                       (let ((left (gethash a before)) (right (gethash b after)))
                         (write-string source out :start at :end (car left))
                         (write-string fresh out :start (car right) :end (cdr right))
                         (setf at (cdr left)))))))
        (mapc #'edit old new)
        (write-string source out :start at)))))

(defun project-files (design name)
  "Return (relative-path . source) pairs for a standalone ASDF application.
Studio owns the view method. Application behavior lives in actions.lisp."
  (let ((pkg (package-id name)))
    (list
     (cons (concatenate 'string name ".asd")
           (format nil "(asdf:defsystem #:~A~%  :depends-on (#:lisp-graphics/ui)~%  :serial t~%  ~
                        :components ((:file \"actions\") (:file \"view\")))~%" name))
     (cons "actions.lisp"
           (format nil "(defpackage #:~A
  (:use #:cl)
  (:local-nicknames (#:ui #:lisp-graphics/ui))
  (:export #:make-application #:last-action #:run))
(in-package #:~A)

(defclass main-view (ui:component)
  ((last-action :initform nil :accessor last-action)
   (texts :initform (make-hash-table :test #'equal) :reader texts)))

(defun text-of (self id default)
  \"Read live text, falling back to the value in Design.\"
  (gethash id (texts self) default))

(defun set-text (self id text)
  \"Change the displayed text until the application is restarted.\"
  (check-type text string)
  (setf (gethash id (texts self)) text)
  (ui:invalidate self))

(defun make-application ()
  \"Create the root component for this application.\"
  (make-instance 'main-view))

(defmethod ui:handle-action ((self main-view) action event)
  \"Record actions without a more specific method.\"
  (setf (last-action self) (list action (ui:event-value event)))
  (format t \"~~&~~S~~%\" (last-action self)))

(defun run (&optional (backend :sdl))
  \"Run the same component on :SDL, :BROWSER or :HEADLESS.\"
  (lisp-graphics/app:run #'make-application :backend backend))
" pkg pkg))
     (cons "view.lisp" (view-source design name)))))
