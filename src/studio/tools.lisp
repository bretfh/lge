(defpackage #:lisp-graphics/studio/tools
  (:use #:cl #:lisp-graphics/scene)
  (:local-nicknames (#:c #:lisp-graphics/studio/core) (#:s #:lisp-graphics/studio/store)
                    (#:a #:lisp-graphics/studio/sessions) (#:e #:lisp-graphics/studio/evaluation)
                    (#:o #:lisp-graphics/studio/objects))
  (:documentation "The five Studio tool groups. Descriptions and validation share the same input contracts.")
  (:export #:catalogue-for #:invoke))
(in-package #:lisp-graphics/studio/tools)

(defvar *extensions* nil
  "Local tools for one launcher session. Grant and schema checks also apply here.")

(defparameter *tools*
  '(("describe_session" nil "Discover the pinned root, project ID, permissions, limits and owned drafts.")
    ("describe_api" nil "Look up a supported Lisp name, such as ui:button, without loading code."
     ("name" :string))
    ("list_operations" nil "Search operation contracts, examples and blocked reasons."
     ("query" :string t) ("offset" :integer t))
    ("describe_operation" nil "Read a versioned contract including the schema hash for preview_change."
     ("operation" :string))
    ("list_subjects" "inspect" "Page through node IDs in a shared scene. Omit scene for a list of scenes."
     ("root" :string) ("scene" :string t) ("offset" :integer t))
    ("inspect_subject" "inspect" "Resolve one field with units, origin and limits in an authorized revision."
     ("root" :string) ("scene" :string) ("node" :string) ("key" :string))
    ("list_uses" "inspect" "Page through expanded instance paths inheriting a field."
     ("root" :string) ("scene" :string) ("node" :string) ("key" :string) ("offset" :integer t))
    ("create_draft" "draft" "Create one private proposal at the shared snapshot. Keep the returned context."
     ("name" :string))
    ("resume_draft" "draft" "Get the current root and context of an owned draft." ("draft" :string))
    ("preview_change" "draft" "Validate a targeted operation with its pinned schema. Pass the returned request to apply_change."
     ("context" :object) ("operation" :string) ("schema" :string)
     ("scene" :string) ("node" :string) ("inputs" :object))
    ("apply_change" "draft" "Commit the exact request returned by preview_change to the private draft. Safe to retry."
     ("request" :object))
    ("diff_draft" "inspect" "Compare an owned draft with its immutable base. No access to Working."
     ("draft" :string) ("offset" :integer t))
    ("run_scenario" "evaluate" "Step an isolated scene at 120 Hz for 0 to 600 ticks. Observe up to 16 actor paths."
     ("context" :object) ("scene" :string) ("ticks" :integer) ("trigger" :string t) ("observe" :array t))
    ("run_checks" "evaluate" "Validate every scene in an owned draft and instantiate the selected scene."
     ("context" :object) ("scene" :string))
    ("seek_frame" "evaluate" "Replay a completed scenario to a tick. Returns observed simulation state, without drawing."
     ("draft" :string) ("job" :string) ("tick" :integer))
    ("job_status" "evaluate" "Read progress or verified evidence for a completed job."
     ("draft" :string) ("job" :string))
    ("cancel_job" "evaluate" "Cancel an active job before evidence publication." ("draft" :string) ("job" :string))
    ("compare_revisions" "inspect" "Page through field differences between two accessible roots."
     ("base" :string) ("root" :string) ("offset" :integer t))
    ("list_findings" "inspect" "List recent check handles on an owned draft." ("draft" :string))
    ("submit_proposal" "submit" "Freeze an owned proposal for developer review. Acceptance and publication stay in Studio."
     ("context" :object))))

(defun available (grant spec)
  (or (not (second spec)) (find (second spec) (field grant "permissions") :test #'equal)))

(defun input-schema (fields)
  (let ((props (object)) (required nil))
    (loop for (name type optional) in fields
          for item = (object "type" (string-downcase type)) do
      (when (eq type :array) (setf (gethash "items" item) (object "type" "string") (gethash "maxItems" item) 16))
      (when (eq type :integer)
        (setf (gethash "minimum" item) 0 (gethash "maximum" item) (if (equal name "ticks") 600 1000000)))
      (unless optional (push name required))
      (setf (gethash name props) item))
    (object "type" "object" "additionalProperties" nil "properties" props
            "required" (coerce (nreverse required) 'vector))))

(defun catalogue-for (session)
  "Return the tools available to SESSION as an MCP tools/list result."
  (let ((grant (a::authorize session)))
    (object "tools"
            (coerce (loop for spec in (append *tools* (mapcar #'car *extensions*)) when (available grant spec)
                          collect (object "name" (first spec) "description" (third spec)
                                          "inputSchema" (input-schema (cdddr spec)))) 'vector))))

(defun check-args (fields args)
  (unless (hash-table-p args) (c::reject "invalid-input" "arguments" "Expected an object."))
  (loop for name being the hash-keys of args unless (assoc name fields :test #'equal)
        do (c::reject "unknown-input" name "Unexpected argument."))
  (loop for (name type optional) in fields do
    (multiple-value-bind (v present) (field args name)
      (unless (if present
                  (case type
                    (:string (and (stringp v) (<= (length v) 1024)))
                    (:integer (typep v '(integer 0 1000000)))
                    (:object (hash-table-p v))
                    (:array (and (vectorp v) (not (stringp v)))))
                  optional)
        (c::reject "invalid-input" name "Missing or incorrectly typed argument.")))))

(defun page (args rows)
  (let ((offset (min (field args "offset" 0) (length rows))))
    (object "total" (length rows) "offset" offset
            "items" (subseq rows offset (min (+ offset 32) (length rows))))))

(defun discover (session)
  (let ((grant (a:describe-session session)))
    (setf (gethash "unavailable" grant)
          (concatenate 'vector
            (vector (object "tools" "accept, publish, install, eval" "reason" "Developer only")
                    (object "tools" "read_pin, capture_view" "reason" "Requires a shared visual review"))
            (loop for spec in *tools* unless (available grant spec)
                  collect (object "tools" (first spec) "reason" (format nil "No ~A permission" (second spec))))))
    grant))

(defun describe-draft (draft)
  (object "context" (c:context draft) "root" (c::draft-root draft)))

(defun edit-tool (session args preview)
  (let* ((ctx (if preview (field args "context") (field args "request")))
         (id (field ctx "draft")) (name (field (if preview args ctx) "operation"))
         (draft (a:owned-draft session id)))
    (a::allowed-edit session name)
    (if preview
        (let ((request (c:make-request draft name (field args "scene") (field args "node")
                                       (field args "inputs") :context ctx)))
          (unless (equal (field request "schema") (field args "schema"))
            (c::reject "stale-schema" "schema" "Describe this operation again."))
          (object "request" request "preview" (c:preview draft request)))
        (let ((receipt (c:commit draft ctx)))
          (object "receipt" receipt "draft" (describe-draft draft))))))

(defun diff (args before after)
  (page args (map 'vector #'car (lisp-graphics/studio/review::changes before (c::copy-data before) after))))

(defun dispatch (session name args)
  (let ((dir (a::session-dir session)) (id (field args "draft"))
        (scene (field args "scene")) (node (field args "node")) (key (field args "key"))
        (root (field args "root")))
    (cond
      ((equal name "describe_session") (discover session))
      ((equal name "describe_api") (lisp-graphics/help:lookup (field args "name")))
      ((equal name "describe_operation") (a:operation-status session (field args "operation")))
      ((equal name "list_operations")
       (let ((grant (a::authorize session)))
         (page args (map 'vector (lambda (op) (a:operation-status session (field op "id") grant))
                         (c:operations (field args "query" ""))))))
      ((equal name "list_subjects")
       (let ((doc (a:shared-project session root)))
         (page args (map 'vector (lambda (n) (object "id" (field n "id") "name" (field n "name")
                                                     "type" (field n "type" "scene")))
                         (if scene (field (find-scene doc scene) "nodes") (field doc "scenes"))))))
      ((equal name "inspect_subject") (c::resolved (a:shared-project session root) scene node key))
      ((equal name "list_uses")
       (let ((doc (a:shared-project session root)))
         (c::resolved doc scene node key)
         (page args (lisp-graphics/studio/commands::affected-uses doc scene node key))))
      ((equal name "create_draft")
       (describe-draft (s:fork dir (field args "name") :root (field (a::authorize session) "shared"))))
      ((equal name "resume_draft") (describe-draft (a:owned-draft session id)))
      ((equal name "preview_change") (edit-tool session args t))
      ((equal name "apply_change") (edit-tool session args nil))
      ((equal name "diff_draft")
       (let* ((state (s::manifest dir)) (row (a::owned session state id)))
         (diff args (s:published dir (field row "base")) (s:published dir (field row "root")))))
      ((equal name "compare_revisions")
       (diff args (a:shared-project session (field args "base")) (a:shared-project session root)))
      ((member name '("run_checks" "run_scenario") :test #'equal) (e:start-job session args))
      ((equal name "job_status") (e:job-status session id (field args "job")))
      ((equal name "seek_frame") (e:seek-frame session id (field args "job") (field args "tick")))
      ((equal name "cancel_job") (e:cancel-job session id (field args "job")))
      ((equal name "list_findings") (e:findings session id))
      ((equal name "submit_proposal") (a:submit session (field args "context"))))))

(defun invoke (session name args)
  "Validate arguments, enforce the current grant and call a Studio tool.
No tool accepts local filenames, Lisp forms, a different store or credentials."
  (let* ((extension (find name *extensions* :test #'equal :key #'caar))
         (spec (or (car extension) (assoc name *tools* :test #'equal))))
    (unless spec (c::reject "unknown-tool" "name" "Unknown or unavailable Studio tool."))
    (a::authorize session (second spec))
    (check-args (cdddr spec) args)
    (a:with-scope (session)
      (if extension (funcall (cdr extension) session name args)
          (values (dispatch session name args))))))
