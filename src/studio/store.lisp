(defpackage #:lisp-graphics/studio/store
  (:use #:cl #:lisp-graphics/scene)
  (:local-nicknames (#:o #:lisp-graphics/studio/objects) (#:c #:lisp-graphics/studio/core)
                    (#:json #:com.inuoe.jzon) (#:impl #:lisp-graphics/implementation) (#:d #:lisp-graphics/studio/documents))
  (:documentation "Durable Studio drafts. CREATE-STORE imports a v1 document into
a separate directory. CHECKOUT resumes work. SAVE publishes the working draft.")
  (:export #:create-store #:open-store #:drafts #:checkout #:fork #:save #:published
           #:revision #:archive-evidence #:read-evidence #:reject-draft #:subject
           #:draft-id #:journal #:project-id))
(in-package #:lisp-graphics/studio/store)

(defvar *accepting* nil)
(defvar *writer-policy* nil)
(defvar *principal* nil)

(defun draft-id (draft)
  "Return the persistent ID to use with CHECKOUT or review."
  (copy-seq (c::draft-id draft)))

(defun pointer (dir &optional (file "HEAD"))
  (string-trim '(#\Return #\Newline) (uiop:read-file-string (merge-pathnames file dir))))

(defun manifest (dir)
  (o:get-object dir (pointer dir)))

(defun entry (state id)
  (or (field (field state "drafts") id)
      (c::reject "unknown-draft" "draft" "No such draft in this project." :actual id)))

(defun active (state id)
  (let ((row (entry state id)))
    (unless (equal "open" (field row "status"))
      (c::reject "closed-draft" "draft" "This proposal has already been reviewed."))
    row))

(defun verify (dir state &optional full)
  (unless (eql 1 (field state "format")) (error "Unsupported Studio manifest version"))
  (let ((seen (object)))
    (flet ((root (id)
             (unless (field seen id)
               (o:read-project dir id)
               (setf (gethash id seen) t))))
      (root (field state "published"))
      (loop for row being the hash-values of (field state "drafts") do
        (root (field row "root"))
        (root (field row "base"))
        (when full
          (when (field row "review") (o:get-object dir (field row "review")))
          (dolist (key '("past" "future"))
            (loop for pair across (field row key) do
              (root (aref pair 0)) (o:get-object dir (aref pair 1))))
          (loop for id across (field row "receipts") do (o:get-object dir id))
          (loop for item across (field row "evidence") do
            (root (field item "root")) (o:get-bytes dir (field item "hash")))))))
  state)

(defun switch-root (dir state previous event)
  (setf (gethash "parent" state) previous
        (gethash "event" state) event
        (gethash "sequence" state) (1+ (field state "sequence" 0)))
  (let ((id (o:put-object dir state)))
    (verify dir (o:get-object dir id))
    (when previous (o:replace-file (merge-pathnames "PREVIOUS" dir) (o:octets previous)))
    (when o:*stage-hook* (funcall o:*stage-hook* :before-switch))
    (o:replace-file (merge-pathnames "HEAD" dir) (o:octets id))
    (when o:*stage-hook* (funcall o:*stage-hook* :after-switch))
    id))

(defun transact (dir event fn)
  (o:locked dir
    (lambda ()
      (let* ((tip (pointer dir)) (state (o:get-object dir tip)))
        (when *writer-policy* (funcall *writer-policy* dir state event))
        (prog1 (funcall fn state)
          (switch-root dir state tip event))))))

(defun new-row (id owner root)
  (object "id" id "owner" owner "base" root "root" root "status" "open" "generation" 0
          "past" #() "future" #() "log" #() "receipts" #() "evidence" #()))

(defun create-store (directory project)
  "Import a v1 PROJECT into a fresh DIRECTORY. Keep the source file intact.
The directory is the store handle. An existing store is never replaced."
  (let ((dir (uiop:ensure-directory-pathname (merge-pathnames directory))))
    (ensure-directories-exist (merge-pathnames "objects/" dir))
    (o:locked dir
      (lambda ()
        (when (or (probe-file (merge-pathnames "HEAD" dir)) (probe-file (merge-pathnames "PREVIOUS" dir)))
          (error "A Studio store already exists at ~A" dir))
        (let* ((root (o:stage-project dir (validate project)))
               (id (c::token))
               (state (object "format" 1 "project" (c::token) "published" root "working" id
                              "drafts" (object id (new-row id "Working" root)))))
          (validate (o:read-project dir root))
          (switch-root dir state nil "import"))))
    dir))

(defun fallback (dir problem)
  (let ((id (handler-case (pointer dir "PREVIOUS") (error () (error problem)))))
    (loop for previous = (and id (o:get-object dir id)) while id
          do (unless (eql 1 (field previous "format")) (error "Unsupported Studio journal"))
             (when (ignore-errors (verify dir previous t))
               (o:replace-file (merge-pathnames "HEAD" dir) (o:octets id))
               (return-from fallback
                 (values dir (format nil "Recovered Studio journal entry ~D. ~A"
                                     (field previous "sequence") problem))))
             (setf id (field previous "parent")))
    (error problem)))

(defun open-store (directory)
  "Verify DIRECTORY on restart. Return the store and, if recovered, a warning.
Restore the latest verifiable predecessor when HEAD is incomplete."
  (let ((dir (uiop:ensure-directory-pathname (merge-pathnames directory))))
    (o:locked dir
      (lambda ()
        (let ((state (handler-case (manifest dir)
                       (error (e) (return-from open-store (fallback dir e))))))
          (unless (eql 1 (field state "format")) (error "Unsupported Studio manifest version"))
          (handler-case (progn (verify dir state t) (values dir nil))
            (error (problem) (fallback dir problem))))))))

(defun project-id (dir)
  "Read the project identity assigned on import. It survives saves and renames."
  (field (manifest dir) "project"))

(defun journal (dir &optional (limit 50))
  "Read up to LIMIT manifest changes, newest first, including older published roots."
  (coerce (loop repeat limit for id = (pointer dir) then (field state "parent")
                for state = (and id (o:get-object dir id)) while id
                collect (object "id" id "event" (field state "event") "sequence" (field state "sequence")
                                "published" (field state "published")))
          'vector))

(defun revision (dir)
  "Return the immutable published project root for this store."
  (field (manifest dir) "published"))

(defun published (dir &optional (root (revision dir)))
  "Read a detached runtime project from ROOT, defaulting to the last explicit save."
  (o:read-project dir root))

(defun drafts (dir)
  "List working and private draft records, including closed proposals and evidence."
  (let ((state (manifest dir)))
    (coerce (loop for row being the hash-values of (field state "drafts") collect row) 'vector)))

(defun check-writer (state draft)
  (let ((row (active state (c::draft-id draft))))
    (unless (and (= (field row "generation") (c::draft-generation draft))
                 (equal (field row "root") (c::draft-root draft)))
      (c::reject "stale-draft" "generation" "Another writer changed this draft."
                 :recovery "Check out the latest draft and review the result."))
    row))

(defun prepend (x vector)
  (concatenate 'vector (vector x) (subseq vector 0 (min 99 (length vector)))))

(defun checkpoint (dir draft doc change direction retry)
  (transact dir (object "action" (string-downcase direction) "draft" (draft-id draft)
                        "label" (field change "label") "operation" (field change "operation" "gesture"))
    (lambda (state)
      (let* ((row (check-writer state draft))
             (old (field row "root"))
             (root (o:stage-project dir (d:document-data doc)))
             (reverse (eq direction :undo))
             (from (if reverse "past" "future")) (to (if reverse "future" "past"))
             (item (vector old (o:put-object dir change))))
        (when (field row "submitted")
          (c::reject "submitted" "draft" "Submitted proposals are frozen. Create another draft."))
        (when *accepting*
          (destructuring-bind (id expected) *accepting*
            (let ((proposal (active state id)))
              (unless (and (equal (field state "working") (draft-id draft))
                           (equal (o:content-id proposal) expected))
                (c::reject "stale-review" "proposal" "The proposal changed during review."))
              (setf (gethash "status" proposal) "accepted"
                    (gethash "review" proposal) (aref item 1)))))
        (setf (gethash "root" row) root
              (gethash "log" row) (prepend old (field row "log" #()))
              (gethash to row) (prepend item (field row to))
              (gethash from row) (if (eq direction :commit) #() (subseq (field row from) 1)))
        (incf (gethash "generation" row))
        (when retry
          (setf (gethash "receipts" row) (prepend (o:put-object dir retry) (field row "receipts"))))
        root))))

(defun restore-stack (dir stack)
  (loop for pair across stack for change = (o:get-object dir (aref pair 1))
        collect (make-instance 'c::stored-entry :record change :loader (version dir (aref pair 0)))))

(defun version (dir root)
  (lambda (&optional document)
    (declare (ignore document)) (make-instance 'd:scene-project :data (published dir root))))

(defun checkout (dir &optional id)
  "Resume an open draft, including undo, redo and retries. Omit ID for Working.
Every commit checks the disk generation and journals the result before returning."
  (let* ((state (manifest dir)) (id (or id (field state "working")))
         (row (active state id)) (root (field row "root"))
         (draft (c:open-draft (published dir root))))
    (setf (c::draft-id draft) (copy-seq id)
          (c::draft-root draft) root
          (c::draft-generation draft) (field row "generation")
          (c::draft-past draft) (restore-stack dir (field row "past"))
          (c::draft-future draft) (restore-stack dir (field row "future"))
          (c::draft-log draft) (map 'list (lambda (root) (version dir root)) (field row "log" #()))
          (c::draft-checkpoint draft)
          (lambda (&rest args) (apply #'checkpoint dir args)))
    (loop for key across (reverse (field row "receipts"))
          for retry = (o:get-object dir key) for c::*request-id* = (aref retry 0)
          do (c::remember-receipt draft (aref retry 1) (aref retry 2)))
    draft))

(defun fork (dir owner &key root)
  "Open a private proposal owned by OWNER at immutable ROOT. Default to
the last completed Working edit, including unsaved work and excluding previews."
  (unless (and (stringp owner) (<= 1 (length (string-trim " " owner)) 80))
    (error "Use a short draft name"))
  (let ((id (c::token)))
    (transact dir (object "action" "fork" "draft" id "base" root)
      (lambda (state)
        (let* ((base (or root (field (entry state (field state "working")) "root")))
               (row (new-row id owner base)))
          (validate (published dir base))
          (when *principal* (setf (gethash "agent" row) *principal*))
          (setf (gethash id (field state "drafts")) row))))
    (checkout dir id)))

(defun save (dir draft)
  "Publish the current Working root. No private draft can publish.
The content ID stays stable across saves of unchanged authored content."
  (impl:with-recursive-lock ((c::draft-lock draft))
    (transact dir "save"
      (lambda (state)
        (let ((row (check-writer state draft)))
          (unless (equal (field state "working") (draft-id draft))
            (c::reject "private-draft" "draft" "Review the proposal in Working first."))
          (setf (gethash "published" state) (field row "root")))))))

(defun reject-draft (dir id expected)
  "Close a proposal matching EXPECTED, its reviewed row hash. Preserve its evidence."
  (transact dir (object "action" "reject" "draft" id)
    (lambda (state)
      (let ((row (active state id)))
        (unless (and (not (equal (field state "working") id))
                     (equal expected (o:content-id row)))
          (c::reject "stale-review" "proposal" "Review the current proposal first."))
        (setf (gethash "status" row) "rejected")))))

(defun archive-evidence (dir draft label bytes)
  "Attach immutable evidence to the exact checked-out revision. Return its handle."
  (impl:with-recursive-lock ((c::draft-lock draft))
    (transact dir (object "action" "evidence" "draft" (draft-id draft))
      (lambda (state)
        (let* ((row (check-writer state draft))
               (handle (object "hash" (o:put-bytes dir bytes) "label" label "root" (field row "root")
                               "bytes" (length bytes))))
          (setf (gethash "evidence" row) (concatenate 'vector (field row "evidence") (vector handle)))
          handle)))))

(defun read-evidence (dir handle)
  "Resolve a retained evidence handle, checking digest and length."
  (unless (loop for row across (drafts dir)
                thereis (find (o:content-id handle) (field row "evidence") :key #'o:content-id :test #'equal))
    (error "Unregistered evidence handle"))
  (let ((bytes (o:get-bytes dir (field handle "hash"))))
    (unless (= (length bytes) (field handle "bytes")) (error "Evidence length mismatch"))
    bytes))

(defun subject (dir draft scene node &key path)
  "Identify a node independently of its label or ordinal. PATH is an optional
expanded actor path in SCENE. ROOT pins the exact source revision."
  (impl:with-recursive-lock ((c::draft-lock draft))
    (let* ((state (manifest dir)) (row (check-writer state draft))
           (doc (c::draft-document draft)))
      (c::target-node doc scene node)
      (when (and path (not (and (or (equal node path)
                                    (uiop:string-prefix-p (concatenate 'string node "/") path))
                                (locate (instantiate doc scene) path))))
        (error "Detached actor path"))
      (object "project" (field state "project") "root" (field row "root")
              "scene" scene "node" node "path" (or path node)))))
