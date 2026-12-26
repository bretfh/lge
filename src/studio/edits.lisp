(in-package #:lisp-graphics/studio)

;;; A Lisp file as a document

(defclass lisp-file (d:document) ((text :initarg :text :reader file-text-of)))
(defclass text-change (d:change)
  ((start :initarg :start :reader change-start))
  (:default-initargs :reference (d:reference nil :file nil) :property :text))

(defmethod d:write-document ((document lisp-file)) (file-text-of document))
(defmethod d:check-document ((document lisp-file)) (source:read-tree (file-text-of document)) document)
(defun with-text (document text) (make-instance (class-of document) :name (d:document-name document) :text text))

(defun text-changes (before after)
  (let ((head (mismatch before after)))
    (when head
      (let* ((room (- (min (length before) (length after)) head))
             (tail (min room (- (length before) (or (mismatch before after :from-end t) 0)))))
        (list (make-instance 'text-change :start head :before (subseq before head (- (length before) tail))
                                          :after (subseq after head (- (length after) tail))))))))

(defun place-of (change text)
  (let* ((start (change-start change)) (before (d:change-before change)) (end (+ start (length before))))
    (if (and (<= end (length text)) (string= before text :start2 start :end2 end)) start
        (let ((at (and (plusp (length before)) (search before text))))
          (if (and at (null (search before text :start2 (1+ at)))) at
              (error "The text around this change is different now"))))))

(defmethod d:reverse-change ((change text-change) was)
  (declare (ignore was))
  (make-instance 'text-change :start (change-start change) :before (d:change-after change) :after (d:change-before change)))
(defmethod d:detach ((change text-change)) change)

(defmethod d:apply-change ((document lisp-file) (change text-change))
  (let* ((text (file-text-of document)) (at (place-of change text)))
    (values (with-text document (source:splice text at (+ at (length (d:change-before change))) (d:change-after change)))
            (make-instance 'text-change :start at :before (d:change-after change) :after (d:change-before change)))))

(defgeneric subject-in (kind document reference)
  (:method (kind document reference) (declare (ignore document reference)) (error "A Lisp file has no ~(~A~)" kind))
  (:method ((kind (eql :file)) document reference) (declare (ignore reference)) document)
  (:method ((kind (eql :definition)) document reference)
    (find (d:reference-id reference) (source:definitions (file-text-of document)) :key #'definition-key :test #'equal))
  (:method ((kind (eql :artwork)) document reference)
    (find (d:reference-id reference) (b:artworks (file-text-of document)) :key #'b:artwork-name :test #'equal))
  (:method ((kind (eql :layer)) document reference)
    (let ((artwork (subject-in :artwork document (d:reference nil :artwork (d:reference-within reference)))))
      (when artwork
        (find (d:reference-id reference) (getf (b:artwork-data artwork) :layers) :key (lambda (layer) (getf layer :id)) :test #'equal))))
  (:method ((kind (eql :control)) document reference)
    (b:find-control (design-of document reference) (d:reference-id reference)))
  (:method ((kind (eql :rule)) document reference)
    (b:find-rule (design-of document reference) (d:reference-id reference))))

(defun design-of (document reference) (b:read-design (file-text-of document) (d:reference-within reference)))
(defun definition-key (definition)
  (format nil "~A ~(~A~)" (source:definition-operator definition)
          (or (source:definition-signature definition) (source:definition-name definition))))

(defmethod d:find-subject ((document lisp-file) reference) (subject-in (d:reference-kind reference) document reference))

(defgeneric property-in (subject property document)
  (:method ((subject lisp-file) property document) (declare (ignore property document)) (file-text-of subject))
  (:method ((definition source:definition) property document)
    (declare (ignore property))
    (values (subseq (file-text-of document) (source:definition-start definition) (source:definition-end definition))
            (source:definition-start definition)))
  (:method ((artwork b:artwork) property document) (declare (ignore document)) (getf (b:artwork-data artwork) property))
  (:method ((layer cons) property document) (declare (ignore document)) (getf layer property))
  (:method ((rule b:rule) property document) (declare (ignore document)) (b:rule-value rule property))
  (:method ((control b:control) property document)
    (declare (ignore document))
    (if (member property (b:properties control))
        (values (b:property-text control property)
                (let ((form (b:property-form control property))) (and form (source:form-start form))))
        (or (b:inline-value control property)
            (b:rule-value (b:find-rule (b:control-design control) (id-selector control)) property)))))

(defun id-selector (control) (format nil "#~A" (b:control-key control)))

(defmethod d:read-property ((document lisp-file) reference property)
  (let ((subject (d:find-subject document reference)))
    (when subject (property-in subject (if (stringp property) (intern (string-upcase property) :keyword) property) document))))

(defmethod d:apply-change ((document lisp-file) (change d:property-change))
  (let* ((text (file-text-of document)) (after (d:change-after change))
         (definition (d:find-subject document (d:change-reference change))))
    (unless (eq :definition (d:reference-kind (d:change-reference change))) (error "Change a definition"))
    (d:apply-change document
                    (or (first (text-changes text (cond ((null definition) (format nil "~A~%~%~A~%" (string-right-trim '(#\Space #\Newline) text) after))
                                                        (t (source:splice text (source:definition-start definition) (source:definition-end definition)
                                                                          (if (eq :absent after) "" after))))))
                        (make-instance 'text-change :start 0 :before "" :after "")))))

(defmethod d:compare ((document lisp-file) (base lisp-file) (other lisp-file))
  (flet ((value (version key) (d:read-subject version (d:reference nil :definition key) :text))
         (keys (version) (mapcar #'definition-key (source:definitions (file-text-of version)))))
    (let* ((names (append (keys base) (keys other)))
           (changes (loop for key in (remove-duplicates names :test #'equal :from-end t)
                          for before = (value base key) for after = (value other key) for current = (value document key)
                          unless (d:same-value before after)
                            collect (make-instance 'd:property-change :reference (d:reference (d:document-name document) :definition key)
                                                                      :property :text :before before :after after :current current
                                                                      :status (cond ((d:same-value current after) :same)
                                                                                    ((d:same-value current before) :ready) (t :conflict))
                                                                      :reason (unless (or (d:same-value current after) (d:same-value current before))
                                                                                "Both edited this definition")))))
      (if (and (null changes) (string/= (file-text-of base) (file-text-of other)))
          (text-changes (file-text-of base) (file-text-of other))
          changes))))

(defmethod d:property-path ((document lisp-file) reference property)
  (list (princ-to-string (d:reference-id reference)) (string-downcase property)))
(defmethod d:change-group ((document lisp-file) change changes)
  (declare (ignore changes)) (format nil "~A" (d:reference-id (d:change-reference change))))

;;; Operations on Lisp source

(defun edit-operation (id kind inputs help function &key (reads (lambda (document subject inputs) (declare (ignore document inputs)) (list (list subject)))))
  (draft:register-operation id inputs help
                            (lambda (document reference inputs)
                              (text-changes (file-text-of document)
                                            (funcall function (or (d:find-subject document reference)
                                                                  (draft::reject "unknown-subject" "subject" (format nil "~A is gone" reference)))
                                                     document (lambda (name) (gethash name inputs)))))
                            :target kind :reads reads :effect "source" :replace t))

(defun property-key (name) (intern (string-upcase (string-left-trim ":" name)) :keyword))
(defun reads-named (document subject inputs)
  (declare (ignore document)) (list (cons subject (property-key (gethash "property" inputs)))))
(defun reads-view (document subject inputs)
  (declare (ignore document inputs))
  (list (cons (d:reference nil :definition (format nil "defmethod (view (~(~A~)))" (d:reference-within subject))) :text)))

(edit-operation "control/set-property" :control '(("property" :string) ("value" :string) ("scope" :string :optional) ("selector" :string :optional))
                "Set a property of a control, or a style of the rule that SELECTOR names, its own by default. An empty value removes it."
                (lambda (control document input)
                  (declare (ignore document))
                  (let ((property (property-key (funcall input "property"))) (value (funcall input "value")) (scope (funcall input "scope")))
                    (cond ((member property (b:properties control)) (b:set-property control property value))
                          ((equal scope "instance") (b:set-inline control property value))
                          (t (b:set-rule (b:control-design control)
                                         (or (funcall input "selector") (id-selector control)) property value)))))
                :reads #'reads-named)
(edit-operation "rule/set-property" :rule '(("property" :string) ("value" :string))
                "Set one property of a stylesheet rule. An empty value removes it."
                (lambda (rule document input)
                  (declare (ignore document))
                  (b:set-rule (b:rule-design rule) (b:rule-selector rule) (property-key (funcall input "property")) (funcall input "value")))
                :reads #'reads-named)
(edit-operation "control/remove" :control nil "Remove a control from its row or column."
                (lambda (control document input) (declare (ignore document input)) (b:remove-control control)) :reads #'reads-view)
(edit-operation "control/insert" :control '(("text" :string) ("before" :string :optional))
                "Add a control, written as Lisp, to a row or column. Name a control to go before it."
                (lambda (control document input)
                  (declare (ignore document))
                  (let ((design (b:control-design control)))
                    (b:insert-control control (b:fresh-ids design (funcall input "text"))
                                      (and (funcall input "before") (b:find-control design (funcall input "before"))))))
                :reads #'reads-view)
(edit-operation "control/move" :control '(("to" :string) ("before" :string :optional))
                "Move a control into another row or column."
                (lambda (control document input)
                  (declare (ignore document))
                  (flet ((named (key) (or (b:find-control (b:control-design control) key) (error "No control ~A" key))))
                    (b:move-control control (named (funcall input "to")) (and (funcall input "before") (named (funcall input "before"))))))
                :reads #'reads-view)
(edit-operation "control/group" :control '(("operator" :string)) "Put a control inside a new row or column."
                (lambda (control document input) (declare (ignore document)) (b:group-control control (funcall input "operator"))) :reads #'reads-view)
(edit-operation "control/resize" :control '(("width" :value) ("height" :value)) "Set a control's width and height together."
                (lambda (control document input)
                  (declare (ignore document))
                  (let* ((class (b:design-class (b:control-design control)))
                         (text (b:set-property control :width (princ-to-string (funcall input "width")))))
                    (b:set-property (b:find-control (b:read-design text class) (b:control-key control))
                                    :height (princ-to-string (funcall input "height")))))
                :reads (lambda (document subject inputs) (declare (ignore document inputs)) (list (cons subject :width) (cons subject :height))))
(edit-operation "definition/replace" :definition '(("text" :string)) "Replace one definition with this text."
                (lambda (definition document input)
                  (let ((text (funcall input "text")))
                    (unless (= 1 (length (source:read-tree text))) (error "Give exactly one form"))
                    (source:splice (file-text-of document) (source:definition-start definition) (source:definition-end definition) text))))
(edit-operation "file/replace" :file '(("text" :string)) "Replace the text of a file."
                (lambda (file document input) (declare (ignore file document)) (funcall input "text")))
(edit-operation "artwork/replace" :artwork '(("data" :string)) "Replace every layer of a drawing."
                (lambda (artwork document input) (b:write-artwork (file-text-of document) artwork (b:read-data (funcall input "data")))))
(draft:register-operation "layer/set-property" '(("property" :string) ("value" :value))
                          "Set one property of a drawing layer. Text values are read as Lisp data."
                          (lambda (document reference inputs)
                            (let* ((artwork (or (subject-in :artwork document (d:reference nil :artwork (d:reference-within reference)))
                                                (error "The drawing is gone")))
                                   (key (property-key (gethash "property" inputs))) (value (gethash "value" inputs))
                                   (value (if (and (stringp value) (not (eq key :id))) (with-standard-io-syntax (let ((*read-eval* nil)) (read-from-string value))) value))
                                   (data (copy-tree (b:artwork-data artwork)))
                                   (layer (find (d:reference-id reference) (getf data :layers) :key (lambda (layer) (getf layer :id)) :test #'equal)))
                              (unless (and layer (not (eq :absent (getf layer key :absent)))) (error "The layer has no ~(~A~)" key))
                              (setf (getf layer key) value)
                              (text-changes (file-text-of document) (b:write-artwork (file-text-of document) artwork data))))
                          :target :layer :reads #'reads-named :effect "source" :replace t)

;;; The documents of a project

(defgeneric read-document (type path text)
  (:method (type path text) (make-instance 'lisp-file :name path :text text)))

(defun full-path (project path) (merge-pathnames path (project-directory project)))
(defun current-text (project path)
  (let ((buffer (gethash (namestring path) (project-buffers project)))) (if buffer (ed:text buffer) (read-text path))))

(defgeneric open-document (project path)
  (:method ((project project) path)
    (let* ((path (full-path project path)) (key (namestring path)) (text (or (current-text project path) (error "~A is missing" path)))
           (known (gethash key (project-documents project))))
      (cond ((null known)
             (attach-document project path (draft:open-draft (read-document (intern (string-upcase (pathname-type path)) :keyword) path text))
                              :writer t))
            ((and (typep (draft:draft-version known) 'lisp-file) (string/= text (file-text-of (draft:draft-version known))))
             (draft:revise known (with-text (draft:draft-version known) text))))
      (gethash key (project-documents project)))))

(defgeneric attach-document (project path draft &key writer)
  (:method ((project project) path draft &key writer)
    (let* ((path (full-path project path)) (known (gethash (namestring path) (project-documents project))))
      (unless (or (null known) (eq known draft))
        (flet ((lost-p (change) (involves-p change known)))
          (setf (project-past project) (remove-if #'lost-p (project-past project))
                (project-future project) (remove-if #'lost-p (project-future project)))))
      (unless (eq known draft)
        (dolist (entry (reverse (draft::draft-past draft)))
          (push (make-instance 'draft-change :project project :draft draft :record (draft:entry-record entry)) (project-past project))))
      (setf (d:document-name (draft:draft-version draft)) path
            (gethash (namestring path) (project-documents project)) draft
            (draft:draft-listener draft) (lambda (direction record) (note-change project draft direction record)))
      (when writer
        (setf (draft:draft-checkpoint draft)
              (lambda (draft document record direction retry)
                (declare (ignore record direction retry))
                (write-draft project path (d:write-document (draft:draft-version draft)) (d:write-document document)))))
      draft)))

(defun write-draft (project path before after)
  (if (eq :each-change (project-saving project))
      (let ((buffer (gethash (namestring path) (project-buffers project))))
        (write-files project (list (list path (if buffer (ed::original buffer) before) after))))
      (let* ((buffer (buffer project path)) (change (first (text-changes (ed:text buffer) after))))
        (when change
          (ed:replace-range buffer (change-start change) (+ (change-start change) (length (d:change-before change))) (d:change-after change))))))

(defgeneric document-path (project draft)
  (:method ((project project) draft)
    (loop for key being the hash-keys of (project-documents project) using (hash-value known)
          when (eq known draft) return (uiop:parse-native-namestring key))))

;;; Edits, and one history for all of them

(defclass draft-change (change)
  ((draft :initarg :draft :reader change-draft)
   (record :initarg :record :reader change-record)))
(defclass edit (draft-change)
  ((request :initarg :request :accessor edit-request)
   (operation :initarg :operation :reader edit-operation-name)
   (subject :initarg :subject :reader edit-subject)
   (inputs :initarg :inputs :accessor edit-inputs)
   (context :initarg :context :reader edit-context)))
(defclass edit-group (change)
  ((label :initarg :label :reader change-label)
   (parts :initarg :parts :accessor change-parts)))

(defmethod change-label ((change draft-change)) (draft::field (change-record change) "label"))
(defmethod changes ((change draft-change)) nil)
(defmethod changes ((change edit))
  (let ((draft (change-draft change)))
    (multiple-value-bind (result candidate) (draft:preview draft (edit-request change))
      (setf (slot-value change 'record) (draft::field result "change"))
      (list (list (document-path (change-project change) draft) (d:write-document (draft:draft-version draft))
                  (d:write-document (if (hash-table-p candidate) (d:with-data (draft:draft-version draft) candidate) candidate)))))))
(defmethod changes ((change edit-group))
  (let ((files nil))
    (dolist (part (change-parts change) (nreverse files))
      (loop for (path before after) in (change-files part)
            for known = (find path files :key #'first :test #'uiop:pathname-equal)
            do (if known (setf (third known) (merged-text (second known) (third known) after)) (push (list path before after) files))))))
(defun merged-text (base mine theirs) (or (merge-text base mine theirs) theirs))

(defgeneric involves-p (change draft)
  (:method (change draft) (declare (ignore change draft)) nil)
  (:method ((change draft-change) draft) (eq draft (change-draft change)))
  (:method ((change edit-group) draft) (some (lambda (part) (involves-p part draft)) (change-parts change))))

(defgeneric change-paths (change)
  (:method ((change change)) (mapcar #'first (change-files change)))
  (:method ((change draft-change)) (list (document-path (change-project change) (change-draft change))))
  (:method ((change edit-group)) (remove-duplicates (mapcan #'change-paths (change-parts change)) :test #'uiop:pathname-equal)))

(defvar *collected* nil)
(defun note-change (project draft direction record)
  (progn
    (flet ((mine-p (change) (and (typep change 'draft-change) (eq draft (change-draft change)) (eq record (change-record change)))))
      (cond (*collected* (when (eq direction :commit) (push (make-instance 'draft-change :project project :draft draft :record record) (cdr *collected*))))
            ((eq direction :commit)
             (push (make-instance 'draft-change :project project :draft draft :record record) (project-past project))
             (setf (project-future project) nil))
            (t (let ((change (find-if #'mine-p (if (eq direction :undo) (project-past project) (project-future project)))))
                 (when change
                   (setf (project-past project) (remove change (project-past project))
                         (project-future project) (remove change (project-future project)))
                   (if (eq direction :undo) (push change (project-future project)) (push change (project-past project))))))))))

(defmacro collecting ((&optional (list (gensym))) &body body)
  `(let* ((*collected* (list :changes)) (,list *collected*)) (declare (ignorable ,list)) ,@body))

(defmethod check-saved ((project project) (change draft-change)) nil)
(defmethod check-saved ((project project) (change edit-group)) (dolist (part (change-parts change)) (check-saved project part)))

(defmethod write-change ((project project) (change edit))
  (draft:commit (change-draft change) (edit-request change))
  change)

(defmethod travel ((project project) (change draft-change) backward)
  (let* ((draft (change-draft change)) (top (first (if backward (draft::draft-past draft) (draft::draft-future draft)))))
    (unless (and top (eq (draft:entry-record top) (change-record change)))
      (error "~A changed since. Undo that first." (file-namestring (document-path project draft))))
    (sync-draft project draft)
    (collecting () (if backward (draft:undo draft) (draft:redo draft)))))

(defun sync-draft (project draft)
  (when (typep (draft:draft-version draft) 'lisp-file) (open-document project (document-path project draft))))

(defun together (project parts function reverse)
  (let ((done nil))
    (handler-bind ((error (lambda (condition)
                            (declare (ignore condition))
                            (loop while done do (funcall reverse (pop done))))))
      (dolist (part parts) (check-saved project part) (push (funcall function part) done)))
    (nreverse done)))

(defmethod write-change ((project project) (change edit-group))
  (setf (change-parts change)
        (together project (change-parts change)
                  (lambda (part) (collecting (made) (write-change project part) (or (second made) part)))
                  (lambda (part) (travel project part t))))
  change)
(defmethod travel ((project project) (change edit-group) backward)
  (together project (if backward (reverse (change-parts change)) (change-parts change))
            (lambda (part) (travel project part backward) part)
            (lambda (part) (travel project part (not backward)))))

(defmethod apply-change ((project project) (change edit))
  (cancel project change)
  (write-change project change)
  (first (project-past project)))

(defun input-text (value)
  (typecase value (null "") (string value) (symbol (string-downcase value)) (character (string value)) (t value)))

(defun operation-for (name reference)
  (cond ((stringp name) name)
        ((eq :scene-node (d:reference-kind reference)) (format nil "scene/~(~A~)" name))
        (t (format nil "~(~A/~A~)" (d:reference-kind reference) name))))

(defgeneric operation-inputs (operation plist)
  (:method (operation plist)
    (let ((ports (map 'list (lambda (port) (cons (draft::field port "name") (draft::field port "type")))
                      (draft::field (draft:describe-operation operation) "inputs")))
          (inputs (make-hash-table :test #'equal)))
      (loop for (key value) on plist by #'cddr
            for name = (let ((name (string-downcase key))) (if (and (equal name "property") (not (assoc name ports :test #'equal))) "key" name))
            for port = (assoc name ports :test #'equal)
            do (when port
                 (let ((value (input-text value)))
                   (setf (gethash name inputs) (if (and (equal "string" (cdr port)) (not (stringp value))) (princ-to-string value) value)))))
      inputs)))

(defgeneric scopes (reference property)
  (:method (reference property) (declare (ignore reference property)) '(:definition)))

(defgeneric propose (project operation &key subject &allow-other-keys)
  (:method ((project project) operation &rest inputs &key subject &allow-other-keys)
    (let* ((subject (or subject (selection project) (error "Select something first")))
           (draft (open-document project (or (d:reference-document subject) (error "The subject names no document"))))
           (operation (operation-for operation subject)) (inputs (alexandria:remove-from-plist inputs :subject)))
      (make-instance 'edit :project project :draft draft :operation operation :subject subject :inputs inputs
                           :context (draft:context draft)
                           :request (draft:make-request draft operation subject nil (operation-inputs operation inputs))))))

(defgeneric group (project label &rest edits)
  (:method ((project project) label &rest edits) (make-instance 'edit-group :project project :label label :parts edits)))

(defgeneric preview (project change &key &allow-other-keys)
  (:method ((project project) (change change) &key)
    (setf (project-preview project) change)
    (change-files change))
  (:method ((project project) (change edit) &rest inputs &key &allow-other-keys)
    (when inputs
      (setf (edit-inputs change) (append inputs (edit-inputs change))
            (edit-request change) (draft:make-request (change-draft change) (edit-operation-name change) (edit-subject change) nil
                                                      (operation-inputs (edit-operation-name change)
                                                                        (reverse-plist (edit-inputs change)))
                                                      :context (edit-context change))
            (change-files change) (changes change)))
    (setf (project-preview project) change)
    (values (change-files change) (draft::field (change-record change) "uses" #()))))
(defun reverse-plist (plist)
  (let ((pairs nil)) (loop for (key value) on plist by #'cddr do (setf pairs (list* key value pairs))) pairs))

(defgeneric cancel (project change)
  (:method ((project project) change) (when (eq change (project-preview project)) (setf (project-preview project) nil))))
(defgeneric commit (project change)
  (:method ((project project) (change change)) (cancel project change) (apply-change project change)))

(defgeneric save (project &key document)
  (:method ((project project) &key document)
    (let ((files (loop for path in (if document (list (full-path project document)) (unsaved-files project))
                       for buffer = (buffer project path)
                       when (ed:modified-p buffer) collect (list path (ed::original buffer) (ed:text buffer)))))
      (when files (write-files project files))
      files)))

(defgeneric select (project &rest references)
  (:method ((project project) &rest references) (setf (project-selection project) references)))
(defgeneric selection (project)
  (:method ((project project)) (values (first (project-selection project)) (project-selection project))))
