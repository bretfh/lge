(defpackage #:lisp-graphics/studio/core
  (:use #:cl #:lisp-graphics/scene/document)
  (:local-nicknames (#:json #:com.inuoe.jzon) (#:impl #:lisp-graphics/implementation)
                    (#:d #:lisp-graphics/studio/documents))
  (:import-from #:lisp-graphics/studio/registry
                #:operation-error #:error-data #:reject #:copy-data
                #:operations #:describe-operation #:register-operation #:property-schema
                #:target-node #:resolved #:number-input #:normalize-inputs #:lookup
                #:operation-description #:operation-apply)
  (:import-from #:lisp-graphics/studio/registry #:operation-target #:operation-reads)
  (:documentation "Headless Studio authoring. OPEN-DRAFT copies a project.
Use OPERATIONS and RESOLVE-PROPERTY to discover edits. MAKE-REQUEST binds
the edit to a specific subject and draft generation. PREVIEW and COMMIT
run the same operation. No running game or browser is required.")
  (:export #:open-draft #:project #:generation #:head #:history #:context
           #:operations #:describe-operation #:register-operation #:property-schema
           #:resolve-property #:make-request #:preview #:validate-request #:commit
           #:undo #:redo #:revise #:draft-checkpoint #:draft-version #:draft-id #:draft-listener #:entry-record #:operation-error #:error-data))
(in-package #:lisp-graphics/studio/core)

(defun fingerprint (text)
  (lisp-graphics/serve/digest:hash-of (babel:string-to-octets text :encoding :utf-8)))

(defun token ()
  (with-open-file (in "/dev/urandom" :element-type '(unsigned-byte 8))
    (format nil "~(~{~2,'0X~}~)" (loop repeat 16 collect (read-byte in)))))

(defstruct (draft (:constructor %draft))
  "One in-memory writer. History holds the changes that lead back, never a copy of the document."
  (id (token)) version head (generation 0) past future log checkpoint root listener
  (lock (impl:make-mutex :name "Studio writer")) (receipts (object)) receipt-order)
(defun draft-document (draft) (d:document-data (draft-version draft)))

(defclass entry ()
  ((record :initarg :record :reader entry-record)
   (steps :initarg :steps :reader entry-steps)))
(defclass stored-entry (entry) ((loader :initarg :loader)))
(defgeneric steps-from (entry document)
  (:method ((entry entry) document) (declare (ignore document)) (entry-steps entry))
  (:method ((entry stored-entry) document)
    (d:compare document document (funcall (slot-value entry 'loader)))))

(defun version-at (draft generation)
  (let ((back (- (draft-generation draft) generation)) (document (draft-version draft)))
    (when (<= 0 back (length (draft-log draft)))
      (loop repeat back for step in (draft-log draft) do (setf document (funcall step document)))
      document)))

(defun resolve-property (draft scene node key)
  "Read an effective property by stable IDs, including schema and origin.
An explicit override remains distinguishable even when equal to the default."
  (impl:with-recursive-lock ((draft-lock draft))
    (copy-data (resolved (draft-document draft) scene node key))))

(defgeneric open-draft (project)
  (:documentation "Start a private, in-memory writer from a validated copy of PROJECT, or from any document.
Each draft has an independent identity, generation, history and retry log.")
  (:method (project) (open-draft (make-instance 'd:scene-project :data (copy-data project))))
  (:method ((document d:document))
    (%draft :version (d:check-document document) :head (head-of document))))

(defgeneric head-of (document)
  (:method ((document d:document)) (fingerprint (d:write-document document)))
  (:method ((document d:record-document)) (lisp-graphics/studio/objects:content-id (d:document-data document))))

(defun project (draft)
  "Return a detached project for inspection, simulation or saving."
  (impl:with-recursive-lock ((draft-lock draft)) (copy-data (draft-document draft))))

(defun generation (draft)
  "Return the monotonic edit counter. Undo and redo also advance it."
  (impl:with-recursive-lock ((draft-lock draft)) (draft-generation draft)))

(defun head (draft)
  "Return the canonical content ID. Use GENERATION to reject stale writes."
  (impl:with-recursive-lock ((draft-lock draft)) (copy-seq (draft-head draft))))

(defun history (draft)
  "List the last hundred committed changes, newest first. Redo entries are excluded."
  (impl:with-recursive-lock ((draft-lock draft))
    (map 'vector (lambda (entry) (copy-data (entry-record entry))) (draft-past draft))))

(defvar *image-revision* "source")

(defun stamp (draft)
  (object "draft" (draft-id draft) "generation" (draft-generation draft) "head" (draft-head draft)
          "image" *image-revision*))

(defun context (draft)
  "Capture the draft ID, generation and head atomically for an editor view."
  (impl:with-recursive-lock ((draft-lock draft)) (copy-data (stamp draft))))

(defun check-stamp (draft request)
  (let ((current (stamp draft)))
    (dolist (key '("draft" "generation" "head" "image"))
      (unless (equal (field current key) (field request key))
        (reject "stale-draft" key "The draft changed. Refresh and review the new value."
                :expected (copy-data (field current key)) :actual (field request key)
                :recovery "Resolve the target again before submitting another edit.")))))

(defun request-reference (request)
  (if (field request "reference") (d:record-reference (field request "reference"))
      (d:reference nil :scene-node (field request "node") :within (field request "scene"))))

(defun request-scope (draft reference) (request-scope-of (draft-version draft) reference))
(defgeneric request-scope-of (document reference)
  (:method ((document d:document) reference)
    (unless (d:find-subject document reference)
      (reject "unknown-subject" "subject" (format nil "~A is gone" reference)))
    "definition")
  (:method ((document d:scene-project) reference)
    (cond ((not (eq :scene-node (d:reference-kind reference))) (call-next-method))
          ((field (target-node (d:document-data document) (d:reference-within reference) (d:reference-id reference)) "source") "instance")
          (t "node"))))

(defun check-reads (draft request op reference inputs)
  (let ((current (stamp draft)))
    (dolist (key '("draft" "image"))
      (unless (equal (field current key) (field request key)) (check-stamp draft request)))
    (unless (eql (field current "generation") (field request "generation"))
      (let ((then (and (integerp (field request "generation")) (version-at draft (field request "generation"))))
            (now (draft-version draft)))
        (unless then (check-stamp draft request))
        (loop for (subject . property) in (operation-reads op then reference inputs)
              for old = (if subject (d:read-subject then subject property) (check-stamp draft request))
              for new = (when subject (d:read-subject now subject property))
              unless (d:same-value old new)
                do (reject "stale-draft" (if property (string-downcase property) "subject")
                           (format nil "~A changed. Refresh and review the new value." (or property subject))
                           :expected (if (eq old :absent) "absent" (copy-data old)) :actual (if (eq new :absent) "absent" (copy-data new))
                           :reference (d:reference-record subject)
                           :recovery "Resolve the target again before submitting another edit."))))))

(defun make-request (draft operation scene node inputs &key (id (token)) context)
  "Address an edit in DRAFT to SCENE and NODE, or to a reference given as SCENE.
INPUTS is a string-keyed object matching DESCRIBE-OPERATION. Keep the same request
for retries. Pass CONTEXT from an earlier view to reject an edit whose inputs changed since."
  (impl:with-recursive-lock ((draft-lock draft))
    (let* ((op (lookup operation)) (given (typep scene 'd:reference))
           (reference (if given scene (d:reference nil :scene-node node :within scene)))
           (scope (request-scope draft reference))
           (request (if context (copy-data context) (stamp draft))))
      (when context (check-reads draft request op reference inputs))
      (setf (gethash "operation" request) operation
            (gethash "version" request) (field (operation-description op) "version")
            (gethash "schema" request) (lisp-graphics/studio/objects:content-id (operation-description op))
            (gethash "request" request) id
            (gethash "scope" request) scope
            (gethash "inputs" request) inputs)
      (if (and given (not (eq :scene-node (d:reference-kind reference))))
          (setf (gethash "reference" request) (d:reference-record reference))
          (setf (gethash "scene" request) (d:reference-within reference) (gethash "node" request) (d:reference-id reference)))
      (copy-data request))))

(defun transition (draft document next past future step record direction retry)
  "Prepare disk state before making this change observable. Caller owns the draft lock."
  (let ((checkpoint (draft-checkpoint draft)))
    (when checkpoint
      (setf (draft-root draft) (funcall checkpoint draft document record direction retry))))
  (setf (draft-version draft) document (draft-head draft) next
        (draft-past draft) past (draft-future draft) future
        (draft-log draft) (recent step (draft-log draft)))
  (incf (draft-generation draft))
  (when (draft-listener draft) (funcall (draft-listener draft) direction record)))

(defun recent (item list) (cons item (if (< (length list) 100) list (subseq list 0 99))))
(defun back (steps) (lambda (document) (nth-value 0 (d:apply-changes document steps))))

(defun publish (draft changes record &optional retry)
  "Install validated CHANGES. Caller holds the writer lock."
  (multiple-value-bind (document reverses) (d:apply-changes (draft-version draft) (mapcar #'d:detach changes))
    (transition draft document (head-of document)
                (recent (make-instance 'entry :record record :steps reverses) (draft-past draft))
                nil (back reverses) record :commit retry)))

(defun checked (fn)
  (handler-case (funcall fn)
    (operation-error (e) (error e))
    (error (e) (reject "invalid-edit" "inputs" (princ-to-string e)))))

(defvar *request-id* nil)

(defun remember-receipt (draft text receipt)
  "Bound the retry window. Older requests still fail the generation check."
  (setf (gethash *request-id* (draft-receipts draft)) (cons text receipt))
  (push *request-id* (draft-receipt-order draft))
  (let ((tail (nthcdr 99 (draft-receipt-order draft))))
    (when (cdr tail)
      (remhash (second tail) (draft-receipts draft))
      (setf (cdr tail) nil))))

(defun evaluate-request (draft request write-p)
  (checked
   (lambda ()
     (unless (hash-table-p request) (reject "invalid-request" "request" "Expected a request object."))
     (let* ((request (copy-data request)) (*request-id* (field request "request"))
            (text (json:stringify request)) (reference (request-reference request))
            (id (field request "operation")) (op (lookup id))
            (description (operation-description op)) (version (field description "version")))
       (unless (and (stringp *request-id*) (<= 1 (length *request-id*) 128))
         (reject "invalid-request" "request" "Use a nonempty request ID of up to 128 characters."))
       (impl:with-recursive-lock ((draft-lock draft))
         (let ((receipt (gethash *request-id* (draft-receipts draft))))
           (when receipt
             (unless (equal (car receipt) text)
               (reject "request-reused" "request" "This request ID already identifies another edit."))
             (when write-p (return-from evaluate-request (copy-data (cdr receipt))))))
         (unless (eql version (field request "version"))
           (reject "wrong-version" "version" "Operation version changed." :expected version
                   :actual (field request "version") :recovery "Read DESCRIBE-OPERATION again."))
         (unless (equal (field request "schema") (lisp-graphics/studio/objects:content-id description))
           (reject "stale-schema" "schema" "The operation contract changed. Preview a new request."))
         (let* ((document (draft-version draft)) (inputs (normalize-inputs op (field request "inputs")))
                (scope (progn (check-reads draft request op reference inputs) (request-scope draft reference))))
           (unless (equal scope (field request "scope"))
             (reject "wrong-scope" "scope" "The target has a different scope." :expected scope))
           (multiple-value-bind (changes change) (operation-changes op document reference inputs)
             (unless (hash-table-p change) (error "Missing change description for ~A" id))
             (setf (gethash "operation" change) id (gethash "version" change) version
                   (gethash "schema" change) (field request "schema")
                   (gethash "scope" change) scope (gethash "inputs" change) inputs
                   (gethash "label" change) (or (field change "label") id))
             (if (field request "reference") (setf (gethash "reference" change) (field request "reference"))
                 (setf (gethash "scene" change) (field request "scene") (gethash "node" change) (field request "node")))
             (let* ((candidate (d:check-document (d:apply-changes document (mapcar #'d:detach changes))))
                    (result (object "request" *request-id* "change" change
                                    "status" (if write-p "committed" "preview")
                                    "previous" (draft-head draft) "head" (head-of candidate)
                                    "generation" (1+ (draft-generation draft))))
                    (receipt (copy-data result)))
               (when write-p
                 (publish draft changes change (vector *request-id* text receipt))
                 (remember-receipt draft text receipt))
               (values (copy-data receipt) (unless write-p (preview-value candidate)))))))))))

(defgeneric preview-value (document)
  (:method ((document d:document)) document)
  (:method ((document d:scene-project)) (d:document-data document)))

(defgeneric edit-title (document description reference inputs)
  (:documentation "What to call an edit in the history.")
  (:method (document description reference inputs)
    (declare (ignore document))
    (format nil "~:[~A~;Set ~:*~A of~*~] ~@[~A~]" (field inputs "property") (field description "title") (d:reference-id reference))))
(defun operation-changes (op document reference inputs)
  (if (operation-target op)
      (let ((changes (progn
                       (unless (or (eq t (operation-target op)) (eq (d:reference-kind reference) (operation-target op)))
                         (reject "wrong-kind" "subject" "This operation edits something else."
                                 :expected (string-downcase (operation-target op)) :actual (string-downcase (d:reference-kind reference))))
                       (funcall (operation-apply op) document reference inputs))))
        (values changes (object "label" (or (field inputs "label") (edit-title document (operation-description op) reference inputs)))))
      (multiple-value-bind (data change)
          (funcall (operation-apply op) (d:document-data (d:working-copy document))
                   (d:reference-within reference) (d:reference-id reference) inputs)
        (values (d:compare document document (d:with-data document data)) change))))

(defun preview (draft request)
  "Validate REQUEST and return a proposed change plus an independent project
as two values. Discard them to cancel. No history, game or view is changed."
  (evaluate-request draft request nil))

(defun validate-request (draft request)
  "Return T and a preview result on success, or NIL and structured error data."
  (handler-case (values t (preview draft request))
    (operation-error (e) (values nil (error-data e)))))

(defun commit (draft request)
  "Recheck REQUEST and publish one change. The last 100 successful request
IDs support exact retries, which return the original receipt.
A stale generation, invalid edit or reused ID signals OPERATION-ERROR."
  (evaluate-request draft request t))

(defun revise (draft document)
  "Take DOCUMENT as it stands elsewhere, such as a file someone typed in. History keeps its place."
  (impl:with-recursive-lock ((draft-lock draft))
    (let ((was (draft-version draft)))
      (setf (draft-version draft) document (draft-head draft) (head-of document)
            (draft-log draft) (recent (lambda (now) (declare (ignore now)) was) (draft-log draft)))
      (incf (draft-generation draft))
      document)))

(defun travel (draft backward context)
  (impl:with-recursive-lock ((draft-lock draft))
    (when context (check-stamp draft context))
    (let ((entry (first (if backward (draft-past draft) (draft-future draft)))))
      (when entry
        (multiple-value-bind (document reverses)
            (d:apply-changes (draft-version draft) (steps-from entry (draft-version draft)))
          (let ((other (make-instance 'entry :record (entry-record entry) :steps reverses)))
            (transition draft document (head-of document)
                        (if backward (rest (draft-past draft)) (cons other (draft-past draft)))
                        (if backward (cons other (draft-future draft)) (rest (draft-future draft)))
                        (back reverses) (entry-record entry) (if backward :undo :redo) nil))
          (copy-data (entry-record entry)))))))

(defun undo (draft &optional context)
  "Undo one transaction and return its change, or NIL. Pass CONTEXT to guard against a stale view."
  (travel draft t context))

(defun redo (draft &optional context)
  "Restore a recorded result without re-running its provider. Return the change or NIL."
  (travel draft nil context))

(loop for (name text) in
      '((draft-id "The ID of DRAFT.") (draft-version "The document as DRAFT has it now.") (draft-listener "A function called after each change, or NIL.")
        (draft-checkpoint "A function that writes each change down before it counts, or NIL.") (entry-record "What the history keeps about one change."))
      do (setf (documentation name 'function) text))
