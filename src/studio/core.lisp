(defpackage #:lisp-graphics/studio/core
  (:use #:cl #:lisp-graphics/scene/document)
  (:local-nicknames (#:json #:com.inuoe.jzon) (#:bt #:bordeaux-threads))
  (:import-from #:lisp-graphics/studio/registry
                #:operation-error #:error-data #:reject #:copy-data
                #:operations #:describe-operation #:register-operation #:property-schema
                #:target-node #:resolved #:number-input #:normalize-inputs #:lookup
                #:operation-description #:operation-apply)
  (:documentation "Headless Studio authoring. OPEN-DRAFT copies a project.
Use OPERATIONS and RESOLVE-PROPERTY to discover edits. MAKE-REQUEST binds
the edit to a specific subject and draft generation. PREVIEW and COMMIT
run the same operation. No running game or browser is required.")
  (:export #:open-draft #:project #:generation #:head #:history #:context
           #:operations #:describe-operation #:register-operation #:property-schema
           #:resolve-property #:make-request #:preview #:validate-request #:commit
           #:undo #:redo #:operation-error #:error-data))
(in-package #:lisp-graphics/studio/core)

(defun fingerprint (text)
  (lisp-graphics/serve/digest:hash-of (sb-ext:string-to-octets text :external-format :utf-8)))

(defun token () (ironclad:byte-array-to-hex-string (ironclad:random-data 16)))

(defstruct (draft (:constructor %draft))
  "One in-memory project writer. All public snapshots are detached from this state."
  (id (token)) document head (generation 0) past future checkpoint root
  (lock (bt:make-lock "Studio writer")) (receipts (object)) receipt-order)

(defun resolve-property (draft scene node key)
  "Read an effective property by stable IDs, including schema and origin.
An explicit override remains distinguishable even when equal to the default."
  (bt:with-lock-held ((draft-lock draft))
    (copy-data (resolved (draft-document draft) scene node key))))

(defun open-draft (project)
  "Start a private, in-memory writer from a validated copy of PROJECT.
Each draft has an independent identity, generation, history and retry log."
  (let ((doc (validate (copy-data project))))
    (%draft :document doc :head (lisp-graphics/studio/objects:content-id doc))))

(defun project (draft)
  "Return a detached project for inspection, simulation or saving."
  (bt:with-lock-held ((draft-lock draft)) (copy-data (draft-document draft))))

(defun generation (draft)
  "Return the monotonic edit counter. Undo and redo also advance it."
  (bt:with-lock-held ((draft-lock draft)) (draft-generation draft)))

(defun head (draft)
  "Return the canonical content ID. Use GENERATION to reject stale writes."
  (bt:with-lock-held ((draft-lock draft)) (copy-seq (draft-head draft))))

(defun history (draft)
  "List the last hundred committed changes, newest first. Redo entries are excluded."
  (bt:with-lock-held ((draft-lock draft))
    (map 'vector (lambda (row) (copy-data (third row))) (draft-past draft))))

(defvar *image-revision* "source")

(defun stamp (draft)
  (object "draft" (draft-id draft) "generation" (draft-generation draft) "head" (draft-head draft)
          "image" *image-revision*))

(defun context (draft)
  "Capture the draft ID, generation and head atomically for an editor view."
  (bt:with-lock-held ((draft-lock draft)) (copy-data (stamp draft))))

(defun check-stamp (draft request)
  (let ((current (stamp draft)))
    (dolist (key '("draft" "generation" "head" "image"))
      (unless (equal (field current key) (field request key))
        (reject "stale-draft" key "The draft changed. Refresh and review the new value."
                :expected (copy-data (field current key)) :actual (field request key)
                :recovery "Resolve the target again before submitting another edit.")))))

(defun make-request (draft operation scene node inputs &key (id (token)) context)
  "Address an edit to SCENE and NODE in DRAFT. INPUTS is a string-keyed
object matching DESCRIBE-OPERATION. Keep the same request for retries.
Pass CONTEXT from an earlier view to reject a stale Inspector edit."
  (bt:with-lock-held ((draft-lock draft))
    (let* ((op (lookup operation)) (doc (draft-document draft))
           (target (target-node doc scene node))
           (request (if context (copy-data context) (stamp draft))))
      (when context (check-stamp draft request))
      (setf (gethash "operation" request) operation
            (gethash "version" request) (field (operation-description op) "version")
            (gethash "schema" request) (lisp-graphics/studio/objects:content-id (operation-description op))
            (gethash "request" request) id
            (gethash "scene" request) scene (gethash "node" request) node
            (gethash "scope" request) (if (field target "source") "instance" "node")
            (gethash "inputs" request) inputs)
      (copy-data request))))

(defun transition (draft doc next past future change direction retry)
  "Prepare disk state before making this change observable. Caller owns the draft lock."
  (let ((checkpoint (draft-checkpoint draft)))
    (when checkpoint (setf (draft-root draft) (funcall checkpoint draft doc change direction retry))))
  (setf (draft-document draft) doc (draft-head draft) next
        (draft-past draft) past (draft-future draft) future)
  (incf (draft-generation draft)))

(defun publish (draft doc change &optional retry)
  "Install one validated document. Caller holds the writer lock."
  (let* ((before (json:stringify (draft-document draft)))
         (text (json:stringify doc)) (next (lisp-graphics/studio/objects:content-id doc))
         (private (parse-project text))
         (snapshot (list (field change "label") before (copy-data change))))
    (let ((past (cons snapshot (draft-past draft))))
      (transition draft private next (if (> (length past) 100) (subseq past 0 100) past)
                  nil change :commit retry))))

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
            (text (json:stringify request)) (scene (field request "scene")) (node (field request "node"))
            (id (field request "operation")) (op (lookup id))
            (description (operation-description op)) (version (field description "version")))
       (unless (and (stringp *request-id*) (<= 1 (length *request-id*) 128))
         (reject "invalid-request" "request" "Use a nonempty request ID of up to 128 characters."))
       (bt:with-lock-held ((draft-lock draft))
         (let ((receipt (gethash *request-id* (draft-receipts draft))))
           (when receipt
             (unless (equal (car receipt) text)
               (reject "request-reused" "request" "This request ID already identifies another edit."))
             (when write-p (return-from evaluate-request (copy-data (cdr receipt))))))
         (check-stamp draft request)
         (unless (eql version (field request "version"))
           (reject "wrong-version" "version" "Operation version changed." :expected version
                   :actual (field request "version") :recovery "Read DESCRIBE-OPERATION again."))
         (unless (equal (field request "schema") (lisp-graphics/studio/objects:content-id description))
           (reject "stale-schema" "schema" "The operation contract changed. Preview a new request."))
         (let* ((doc (copy-data (draft-document draft))) (target (target-node doc scene node))
                (scope (if (field target "source") "instance" "node"))
                (inputs (normalize-inputs op (field request "inputs"))))
           (unless (equal scope (field request "scope"))
             (reject "wrong-scope" "scope" "The target has a different scope." :expected scope))
           (multiple-value-bind (candidate change)
               (funcall (operation-apply op) doc scene node inputs)
             (validate candidate)
             (unless (hash-table-p change) (error "Missing change description for ~A" id))
             (setf (gethash "operation" change) id (gethash "version" change) version
                   (gethash "schema" change) (field request "schema")
                   (gethash "scene" change) scene (gethash "node" change) node
                   (gethash "scope" change) scope (gethash "inputs" change) inputs
                   (gethash "label" change) (or (field change "label") id))
             (let* ((next (lisp-graphics/studio/objects:content-id candidate))
                    (result (object "request" *request-id* "change" change
                                    "status" (if write-p "committed" "preview")
                                    "previous" (draft-head draft) "head" next
                                    "generation" (1+ (draft-generation draft))))
                    (receipt (copy-data result)))
               (when write-p
                 (publish draft candidate change (vector *request-id* text receipt))
                 (remember-receipt draft text receipt))
               (values (copy-data receipt) (unless write-p candidate))))))))))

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

(defun travel (draft backward context)
  (bt:with-lock-held ((draft-lock draft))
    (when context (check-stamp draft context))
    (let ((entry (first (if backward (draft-past draft) (draft-future draft)))))
      (when entry
        (let* ((doc (parse-project (second entry)))
               (reverse-entry (list (first entry) (json:stringify (draft-document draft)) (third entry))))
          (transition draft doc (lisp-graphics/studio/objects:content-id doc)
                      (if backward (rest (draft-past draft)) (cons reverse-entry (draft-past draft)))
                      (if backward (cons reverse-entry (draft-future draft)) (rest (draft-future draft)))
                      (third entry) (if backward :undo :redo) nil)
          (copy-data (third entry)))))))

(defun undo (draft &optional context)
  "Undo one transaction and return its change, or NIL. Pass CONTEXT to guard against a stale view."
  (travel draft t context))

(defun redo (draft &optional context)
  "Restore a recorded result without re-running its provider. Return the change or NIL."
  (travel draft nil context))
