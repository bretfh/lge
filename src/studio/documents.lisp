(defpackage #:lisp-graphics/studio/documents
  (:use #:cl #:lisp-graphics/scene/document)
  (:import-from #:lisp-graphics/studio/registry #:reject #:copy-data)
  (:import-from #:lisp-graphics/studio/objects #:encode)
  (:local-nicknames (#:json #:com.inuoe.jzon))
  (:export #:reference #:reference-document #:reference-kind #:reference-id #:reference-within #:reference-image
           #:reference-record #:record-reference
           #:document #:document-name #:record-document #:scene-project #:document-data #:with-data
           #:find-subject #:read-property #:apply-change #:compare #:write-document #:check-document #:working-copy
           #:change #:change-reference #:change-property #:change-before #:change-after #:change-current
           #:change-status #:change-reason #:change-group #:property-change #:members-change
           #:reverse-change #:apply-changes #:subject-path #:path-reference #:property-path #:member-id #:divisible-p
           #:change-steps #:dependency #:same-value #:read-subject #:describe-value #:detach))
(in-package #:lisp-graphics/studio/documents)

(defclass reference ()
  ((document :initarg :document :initform nil :reader reference-document)
   (kind :initarg :kind :reader reference-kind)
   (id :initarg :id :initform nil :reader reference-id)
   (within :initarg :within :initform nil :reader reference-within)
   (image :initarg :image :initform nil :reader reference-image)))

(defun reference (document kind id &key within image)
  (make-instance 'reference :document document :kind kind :id id :within within :image image))

(defmethod print-object ((reference reference) stream)
  (print-unreadable-object (reference stream)
    (format stream "~(~A~) ~A~@[ in ~A~]" (reference-kind reference) (reference-id reference) (reference-within reference))))

(defun reference-record (reference)
  (let ((record (object "kind" (string-downcase (reference-kind reference)) "id" (reference-id reference))))
    (when (reference-document reference) (setf (gethash "document" record) (princ-to-string (reference-document reference))))
    (when (reference-within reference) (setf (gethash "within" record) (reference-within reference)))
    record))

(defun record-reference (record)
  (reference (field record "document") (intern (string-upcase (field record "kind")) :keyword) (field record "id")
             :within (field record "within")))

(defclass document () ((name :initarg :name :initform nil :accessor document-name))
  (:documentation "Something Studio edits. Its methods find subjects, read properties and apply changes."))
(defclass record-document (document) ((data :initarg :data :reader document-data)))
(defclass scene-project (record-document) ())

(defclass change ()
  ((reference :initarg :reference :reader change-reference)
   (property :initarg :property :initform nil :reader change-property)
   (before :initarg :before :initform :absent :accessor change-before)
   (after :initarg :after :initform :absent :accessor change-after)
   (current :initarg :current :initform :absent :accessor change-current)
   (status :initarg :status :initform :ready :accessor change-status)
   (reason :initarg :reason :initform nil :accessor change-reason)))
(defclass property-change (change) ())
(defclass members-change (change) ())

(defmethod print-object ((change change) stream)
  (print-unreadable-object (change stream :type t)
    (format stream "~A ~A ~(~A~)" (change-property change) (change-reference change) (change-status change))))

(defgeneric find-subject (document reference))
(defgeneric read-property (document reference property))
(defgeneric apply-change (document change))
(defgeneric compare (document base other))
(defgeneric write-document (document))
(defgeneric check-document (document) (:method ((document document)) document))
(defgeneric working-copy (document))
(defgeneric reverse-change (change was)
  (:method ((change change) was)
    (make-instance (class-of change) :reference (change-reference change) :property (change-property change)
                                     :before (change-after change) :after was)))

(defun same-value (a b)
  (or (eq a b)
      (and (numberp a) (numberp b) (= a b))
      (and (stringp a) (stringp b) (string= a b))
      (and (or (hash-table-p a) (and (vectorp a) (not (stringp a))))
           (or (hash-table-p b) (and (vectorp b) (not (stringp b))))
           (equal (encode a) (encode b)))))

(defun apply-changes (document changes)
  (let ((reverses nil))
    (dolist (change changes (values document reverses))
      (multiple-value-bind (next reverse) (apply-change document change)
        (push reverse reverses)
        (setf document next)))))

(defun read-subject (document reference property)
  (or (if property
          (when (find-subject document reference) (nth-value 0 (read-property document reference property)))
          (find-subject document reference))
      :absent))

(defgeneric subject-path (document reference)
  (:method ((document record-document) reference)
    (if (eq :record (reference-kind reference)) (reference-id reference)
        (reject "unknown-kind" "kind" (format nil "Nothing here is a ~(~A~)" (reference-kind reference))))))
(defgeneric path-reference (document path)
  (:method ((document record-document) path)
    (values (reference (document-name document) :record (butlast path)) (first (last path)))))
(defgeneric property-path (document reference property)
  (:method ((document record-document) reference property)
    (append (subject-path document reference) (list (if (stringp property) property (string-downcase property))))))
(defgeneric member-id (document item) (:method ((document record-document) item) (field item "name")))
(defgeneric divisible-p (document path) (:method ((document record-document) path) (declare (ignore path)) t))

(defun collection-p (value) (and (vectorp value) (not (stringp value)) (every #'hash-table-p value)))
(defun member-at (document items id)
  (when (vectorp items) (find id items :key (lambda (item) (member-id document item)) :test #'equal)))

(defun value-at (document path)
  (loop with value = (document-data document) for step in path
        do (setf value (etypecase step
                         (string (if (hash-table-p value) (field value step :absent) :absent))
                         (cons (or (member-at document value (second step)) :absent))))
        until (eq value :absent) finally (return value)))

(defun copy-record (table)
  (let ((copy (make-hash-table :test (hash-table-test table) :size (hash-table-count table))))
    (maphash (lambda (key value) (setf (gethash key copy) value)) table)
    copy))

(defun with-value (document value path new)
  (if (null path) new
      (let ((step (first path)))
        (etypecase step
          (string (let ((copy (copy-record value)))
                    (if (and (null (rest path)) (eq new :absent)) (remhash step copy)
                        (setf (gethash step copy) (with-value document (field value step) (rest path) new)))
                    copy))
          (cons (let* ((copy (copy-seq value))
                       (at (position (second step) copy :key (lambda (item) (member-id document item)) :test #'equal)))
                  (setf (aref copy at) (with-value document (aref copy at) (rest path) new))
                  copy))))))

(defgeneric with-data (document data)
  (:method ((document record-document) data)
    (make-instance (class-of document) :name (document-name document) :data data)))

(defmethod find-subject ((document record-document) reference)
  (let ((value (value-at document (subject-path document reference)))) (unless (eq value :absent) value)))

(defmethod read-property ((document record-document) reference property)
  (let ((path (property-path document reference property))) (values (value-at document path) path)))

(defun change-steps (document change)
  (property-path document (change-reference change) (change-property change)))

(defun check-subject (document change)
  (unless (find-subject document (change-reference change))
    (reject "unknown-subject" "subject" (format nil "~A is gone" (change-reference change)))))

(defmethod apply-change ((document record-document) (change property-change))
  (check-subject document change)
  (let* ((path (change-steps document change)) (was (value-at document path)))
    (values (with-data document (with-value document (document-data document) path (change-after change)))
            (reverse-change change was))))

(defmethod apply-change ((document record-document) (change members-change))
  (check-subject document change)
  (let* ((path (change-steps document change)) (was (value-at document path)))
    (values (with-data document
              (with-value document (document-data document) path
                (map 'vector (lambda (item) (or (member-at document was (member-id document item)) item)) (change-after change))))
            (reverse-change change was))))

(defgeneric detach (change)
  (:method ((change change))
    (unless (eq :absent (change-after change)) (setf (change-after change) (copy-data (change-after change))))
    change))

(defmethod working-copy ((document record-document))
  (labels ((spine (value path)
             (cond ((and (hash-table-p value) (divisible-p document path))
                    (let ((copy (copy-record value)))
                      (maphash (lambda (key inner) (setf (gethash key copy) (spine inner (append path (list key))))) value)
                      copy))
                   ((and (collection-p value) (divisible-p document path))
                    (map 'vector (lambda (item) (spine item (append path '((:member))))) value))
                   (t value))))
    (with-data document (spine (document-data document) nil))))

(defmethod write-document ((document record-document))
  (format nil "~A~%" (json:stringify (document-data document) :pretty t)))

(defgeneric dependency (document base change)
  (:method (document base change) (declare (ignore document base change)) nil))
(defgeneric change-group (document change changes)
  (:method (document change changes) (declare (ignore changes))
    (format nil "~A" (property-path document (change-reference change) (change-property change)))))

(defun settle-status (document base change blocked)
  (with-accessors ((before change-before) (after change-after) (current change-current)
                   (status change-status) (reason change-reason)) change
    (setf reason (or reason (dependency document base change))
          status (cond (blocked :blocked) ((same-value current after) :same)
                       ((or reason (not (same-value current before))) :conflict) (t :ready)))
    (when (and (eq status :conflict) (null reason)) (setf reason "Both edited this value"))
    change))

(defun ids-of (document items) (map 'list (lambda (item) (member-id document item)) items))
(defun distinct-p (ids) (and (every #'identity ids) (= (length ids) (length (remove-duplicates ids :test #'equal)))))

(defmethod compare ((document record-document) (base record-document) (other record-document))
  (let ((changes nil))
    (labels
        ((note (class path before after &key blocked reason)
           (multiple-value-bind (reference property) (path-reference document path)
             (let* ((parent (value-at document (butlast path))) (current (value-at document path))
                    (change (make-instance class :reference reference :property property :before before :after after
                                                 :current current :reason (if (eq parent :absent) "Target was deleted" reason))))
               (push (settle-status document base change (or blocked (eq parent :absent))) changes))))
         (fields (old new path)
           (loop for key in (sort (remove-duplicates (append (alexandria:hash-table-keys old) (alexandria:hash-table-keys new))
                                                     :test #'equal) #'string<)
                 do (differ (field old key :absent) (field new key :absent) (append path (list key)))))
         (differ (old new path)
           (cond ((eq old new))
                 ((and (hash-table-p old) (hash-table-p new) (divisible-p document path)) (fields old new path))
                 ((and (collection-p old) (collection-p new) (divisible-p document path)
                       (distinct-p (ids-of document old)) (distinct-p (ids-of document new)))
                  (members old new path))
                 ((not (same-value old new)) (note 'property-change path old new))))
         (members (old new path)
           (let* ((before (ids-of document old)) (after (ids-of document new)) (live (value-at document path))
                  (now (unless (eq live :absent) (ids-of document live))))
             (unless (equal before after)
               (let ((collision (or (not (equal before now))
                                    (loop for id in before
                                          thereis (and (not (member id after :test #'equal))
                                                       (not (same-value (member-at document old id) (member-at document live id))))))))
                 (note 'members-change path old new :blocked collision
                       :reason (when collision "Membership changed or a deleted object was edited. Rebase this proposal."))))
             (loop for id in before for target = (member-at document new id)
                   when target do (differ (member-at document old id) target (append path (list (list :member id))))))))
      (differ (document-data base) (document-data other) nil))
    (nreverse changes)))

(defgeneric describe-value (change value)
  (:method ((change change) value) (if (eq value :absent) (object "present" 0) (object "present" 1 "value" value)))
  (:method ((change members-change) value)
    (object "present" 1 "value" (if (eq value :absent) #() (map 'vector (lambda (item) (field item "id" (field item "name"))) value)))))

(defmethod member-id ((document scene-project) item) (field item "id"))
(defmethod check-document ((document scene-project)) (validate (document-data document)) document)

(defmethod divisible-p ((document scene-project) path)
  (or (null path) (equal path '("scenes")) (consp (first (last path)))
      (and (= 3 (length path)) (equal "nodes" (third path)))
      (and (= 5 (length path)) (equal "props" (fifth path)))))

(defmethod subject-path ((document scene-project) reference)
  (case (reference-kind reference)
    (:project nil)
    (:scene (list "scenes" (list :member (reference-id reference))))
    (:scene-node (list "scenes" (list :member (reference-within reference)) "nodes" (list :member (reference-id reference))))
    (t (call-next-method))))

(defmethod property-path ((document scene-project) reference property)
  (if (and (eq :scene-node (reference-kind reference)) (stringp property))
      (append (subject-path document reference) (list "props" property))
      (call-next-method)))

(defmethod path-reference ((document scene-project) path)
  (flet ((named (key) (intern (string-upcase key) :keyword)) (it (kind id &optional within) (reference (document-name document) kind id :within within)))
    (destructuring-bind (first &optional scene third node fifth sixth) path
      (cond ((null scene) (values (it :project nil) (named first)))
            ((null node) (values (it :scene (second scene)) (named third)))
            (sixth (values (it :scene-node (second node) (second scene)) sixth))
            (t (values (it :scene-node (second node) (second scene)) (named fifth)))))))

(defun timing-p (property) (member property '("clip" "phase" "keys") :test #'equal))

(defmethod dependency ((document scene-project) base change)
  (let ((reference (change-reference change)))
    (when (eq :scene-node (reference-kind reference))
      (flet ((node (version id) (find-subject version (reference nil :scene-node id :within (reference-within reference))))
             (scene (version id) (find-subject version (reference nil :scene id)))
             (moved (a b keys) (notevery (lambda (key) (same-value (field a key :absent) (field b key :absent))) keys)))
        (loop for id = (reference-id reference) then (field a "parent") while id
              for a = (node base id) for b = (node document id)
              do (when (or (null b) (moved a b '("parent" "source" "type" "asset"))) (return "Hierarchy or asset changed"))
                 (when (and (field a "source") (not (same-value (scene base (field a "source")) (scene document (field a "source")))))
                   (return "Source scene changed"))
                 (when (and (timing-p (change-property change)) (moved (field a "props") (field b "props") '("clip" "phase" "keys")))
                   (return "Animation timing or joint keys changed")))))))

(defmethod change-group ((document scene-project) change changes)
  (let ((reference (change-reference change)))
    (cond ((some (lambda (change) (or (typep change 'members-change)
                                      (member (change-property change) '(:parent :source :target :type :entry))))
                 changes)
           "structure")
          ((timing-p (change-property change))
           (lisp-graphics/studio/objects:content-id (vector (reference-within reference) (reference-id reference) "animation")))
          (t (lisp-graphics/studio/objects:content-id (format nil "~S" (change-steps document change)))))))

(loop for (name text) in
      '((reference "Name the subject of KIND with ID in DOCUMENT, inside another subject when WITHIN is given.")
        (reference-record "REFERENCE as data that can be written to a file.") (record-reference "The reference RECORD describes.")
        (reference-kind "What sort of subject REFERENCE names.") (reference-id "The ID that stays the same while its subject exists.")
        (reference-within "The subject this one belongs to, or NIL.") (reference-document "The document REFERENCE is about, or NIL.") (reference-image "The Lisp image REFERENCE belongs to, or NIL.")
        (document-name "What to call DOCUMENT.") (document-data "What DOCUMENT holds.")
        (find-subject "What REFERENCE names in DOCUMENT, or NIL once it is gone.") (read-property "The value of PROPERTY, or :ABSENT.")
        (read-subject "A whole subject, or one PROPERTY of it.") (apply-change "DOCUMENT with CHANGE made. The original is untouched.")
        (apply-changes "DOCUMENT with every one of CHANGES made.") (compare "The changes that carry what OTHER did to BASE over to DOCUMENT.")
        (write-document "DOCUMENT as text.") (check-document "Answer DOCUMENT, or signal what is wrong with it.") (working-copy "A document that can be altered in place.")
        (reverse-change "The change that takes CHANGE back.") (same-value "Whether two values read the same.") (detach "CHANGE without what it shares with its document.")
        (dependency "The change of BASE that CHANGE needs, or NIL.") (change-group "A name shared by the changes that are decided together.")
        (change-steps "Where in DOCUMENT CHANGE takes place.") (change-reference "The subject CHANGE is about.") (change-property "The property CHANGE is about.")
        (change-before "The value before CHANGE.") (change-current "The value in the document now.") (change-after "The value CHANGE sets.")
        (change-status "Whether CHANGE is ready, the same, in conflict or blocked.") (change-reason "Why CHANGE is blocked, or NIL.")
        (describe-value "A value of CHANGE as data to show.") (divisible-p "Whether two people's edits inside PATH can be combined.") (member-id "What tells ITEM apart from the others in its list.")
        (subject-path "The steps to the subject of REFERENCE.") (path-reference "The reference for the subject at PATH.") (property-path "The steps to PROPERTY.")
        (with-data "DOCUMENT holding DATA instead."))
      do (setf (documentation name 'function) text))
