(defpackage #:lisp-graphics/studio/sessions
  (:use #:cl #:lisp-graphics/scene)
  (:local-nicknames (#:s #:lisp-graphics/studio/store) (#:o #:lisp-graphics/studio/objects)
                    (#:c #:lisp-graphics/studio/core))
  (:documentation "Developer-issued grants for a single project and a pinned shared snapshot.
Keep the credential on the client side. Studio persists only its public identifier.")
  (:export #:issue-session #:connect #:revoke #:sessions #:describe-session
           #:with-scope #:operation-status #:owned-draft #:shared-project #:submit))
(in-package #:lisp-graphics/studio/sessions)

(defstruct (session (:constructor make-link (dir id))) dir id)
(defparameter *permissions* '("inspect" "draft" "evaluate" "submit"))

(defun denied (&optional (message "This session does not allow that action."))
  (c::reject "permission-denied" "session" message
             :recovery "Ask the developer for a suitable project session."))

(defun sessions (dir)
  "List public session records for this developer-owned Studio store."
  (let ((state (s::manifest dir)))
    (coerce (loop for grant being the hash-values of (field state "sessions" (object)) collect grant)
            'vector)))

(defun signature-of (id)
  (o:content-id (c:describe-operation id)))

(defun issue-session (dir label &key (permissions *permissions*) (seconds 28800) working
                                    (operations
                                     (loop for op across (c:operations) for id = (field op "id")
                                           when (and (uiop:string-prefix-p "scene/" id)
                                                     (not (member id '("scene/new-project" "scene/import")
                                                                  :test #'equal)))
                                             collect id)))
  "Grant LABEL a scoped session. Return the secret once and a public session ID.
Pin Published unless WORKING explicitly shares a checkpoint of unsaved work.
PERMISSIONS can contain inspect, draft, evaluate and submit. OPERATIONS
is an explicit allowlist of trusted operation names. Lifetime is at most a day."
  (unless (and (stringp label) (<= 1 (length label) 80)
               (typep seconds '(integer 1 86400))
               (every (lambda (x) (member x *permissions* :test #'equal)) permissions))
    (error "Invalid Studio session options"))
  (let* ((secret (concatenate 'string (c::token) (c::token)))
         (id (o:content-id secret)) (schemas (object)))
    (map nil (lambda (name) (setf (gethash name schemas) (signature-of name))) operations)
    (s::transact dir (object "action" "grant" "session" id)
      (lambda (state)
        (unless (field state "sessions") (setf (gethash "sessions" state) (object)))
        (setf (gethash id (field state "sessions"))
              (object "id" id "project" (field state "project") "label" label
                      "expires" (+ (get-universal-time) seconds) "schemas" schemas
                      "permissions" (coerce permissions 'vector)
                      "shared" (if working (field (s::entry state (field state "working")) "root")
                                   (field state "published"))))))
    (values secret id)))

(defun revoked-file (dir id)
  (merge-pathnames (concatenate 'string "revoked-" id) dir))

(defun revoke (dir id)
  "Immediately revoke a public session ID, even across journal fallback.
Previously created drafts and evidence remain available to the developer."
  (s::transact dir (object "action" "revoke" "session" id)
    (lambda (state)
      (let ((row (field (field state "sessions" (object)) id)))
        (unless row (error "Unknown session"))
        (o:replace-file (revoked-file dir id) (o:octets "revoked"))
        (setf (gethash "revoked" row) 1)))))

(defun authorize (session &optional permission (state (s::manifest (session-dir session))))
  (let* ((id (session-id session)) (grant (field (field state "sessions" (object)) id)))
    (unless (and grant (equal (field grant "project") (field state "project"))
                 (not (field grant "revoked")) (not (probe-file (revoked-file (session-dir session) id)))
                 (< (get-universal-time) (field grant "expires"))
                 (or (null permission) (find permission (field grant "permissions") :test #'equal)))
      (denied))
    grant))

(defun connect (dir secret)
  "Authenticate a credential against one existing store. Does not issue a grant."
  (unless (and (stringp secret) (= (length secret) 64)) (denied))
  (let ((link (make-link dir (o:content-id secret))))
    (authorize link)
    link))

(defun owned (session state id)
  (let ((row (field (field state "drafts") id)))
    (unless (and row (not (equal id (field state "working")))
                 (equal (field row "agent") (session-id session)))
      (denied "Only this session's private drafts are accessible."))
    row))

(defun summary (row)
  (let ((out (object)))
    (dolist (key '("id" "owner" "root" "base" "generation" "status" "submitted") out)
      (when (field row key) (setf (gethash key out) (field row key))))))

(defun describe-session (session)
  "Report the granted snapshot, expiry, permissions, limits and owned drafts."
  (let* ((state (s::manifest (session-dir session))) (grant (authorize session nil state)))
    (remhash "schemas" grant)
    (setf (gethash "drafts" grant)
          (coerce (loop for row being the hash-values of (field state "drafts")
                        when (equal (session-id session) (field row "agent")) collect (summary row))
                  'vector)
          (gethash "limits" grant) (object "drafts" 16 "page" 32 "requestBytes" 65536 "ticks" 600))
    grant))

(defun operation-status (session id &optional (grant (authorize session)))
  "Return the current operation contract and a reason when the session cannot use it."
  (let* ((op (c:describe-operation id)) (signature (o:content-id op))
         (allowed (field (field grant "schemas") id))
         (reason (cond ((not (find "draft" (field grant "permissions") :test #'equal))
                        "No draft permission")
                       ((not allowed) "Operation outside this grant")
                       ((not (equal allowed signature)) "Schema changed since authorization")
                       ((and (equal id "scene/add-figure") (not (lisp-graphics/scene:rigs))) "No loaded rig"))))
    (setf (gethash "schema" op) signature)
    (when reason (setf (gethash "blocked" op) reason))
    op))

(defun allowed-edit (session name &optional (grant (authorize session "draft")))
  (let ((op (operation-status session name grant)))
    (when (field op "blocked")
      (if (and (field (field grant "schemas") name)
               (not (equal (field (field grant "schemas") name) (field op "schema"))))
          (c::reject "stale-schema" "schema" "Operation changed. Request a new grant.")
          (denied (field op "blocked"))))))

(defun write-check (session dir state event)
  (unless (and (equal dir (session-dir session)) (hash-table-p event)) (denied))
  (let* ((action (field event "action")) (id (field event "draft"))
         (perm (cond ((member action '("fork" "commit") :test #'equal) "draft")
                     ((equal action "evidence") "evaluate") ((equal action "submit") "submit")
                     (t (denied))))
         (grant (authorize session perm state)))
    (cond
      ((equal action "fork")
       (unless (equal (field event "base") (field grant "shared")) (denied))
       (when (>= (loop for row being the hash-values of (field state "drafts")
                       count (equal (session-id session) (field row "agent"))) 16)
         (denied "Draft limit reached.")))
      (t
       (let ((row (owned session state id)))
         (when (or (field row "submitted") (not (equal (field row "status") "open")))
           (c::reject "closed-draft" "draft" "This proposal is frozen."))
         (when (equal action "commit")
           (allowed-edit session (field event "operation") grant)))))))

(defmacro with-scope ((session) &body body)
  "Enforce the session's permissions under the store's publication lock."
  (let ((link (gensym)))
    `(let* ((,link ,session)
            (s::*principal* (copy-seq (session-id ,link)))
            (s::*writer-policy* (lambda (dir state event) (write-check ,link dir state event))))
       (authorize ,link)
       ,@body)))

(defun owned-draft (session id)
  "Resume one of the session's open drafts. Check ownership before reading its contents."
  (let* ((dir (session-dir session)) (state (s::manifest dir)))
    (authorize session nil state)
    (owned session state id)
    (s:checkout dir id)))

(defun shared-project (session root)
  "Read only the pinned snapshot or the current root of an owned draft."
  (let* ((dir (session-dir session)) (state (s::manifest dir))
         (grant (authorize session "inspect" state)))
    (unless (or (equal root (field grant "shared"))
                (loop for row being the hash-values of (field state "drafts")
                      thereis (and (equal (session-id session) (field row "agent"))
                                   (equal root (field row "root")))))
      (denied "Revision outside this grant."))
    (s:published dir root)))

(defun submit (session context)
  "Freeze a nonempty proposal at the reviewed generation. Working stays separate."
  (with-scope (session)
    (let* ((id (field context "draft")) (draft (owned-draft session id)))
      (c::check-stamp draft context)
      (s::transact (session-dir session) (object "action" "submit" "draft" id)
        (lambda (state)
          (let ((row (s::check-writer state draft)))
            (when (equal (field row "root") (field row "base"))
              (c::reject "empty-review" "draft" "No changes to submit."))
            (setf (gethash "submitted" row) 1)
            (summary row)))))))
