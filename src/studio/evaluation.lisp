(defpackage #:lisp-graphics/studio/evaluation
  (:use #:cl #:lisp-graphics/scene)
  (:local-nicknames (#:s #:lisp-graphics/studio/store) (#:a #:lisp-graphics/studio/sessions)
                    (#:c #:lisp-graphics/studio/core) (#:o #:lisp-graphics/studio/objects) (#:impl #:lisp-graphics/implementation) (#:json #:com.inuoe.jzon))
  (:documentation "Short, cancellable scene checks in the standalone tool process.")
  (:export #:start-job #:job-status #:cancel-job #:findings #:seek-frame))
(in-package #:lisp-graphics/studio/evaluation)

(defvar *lock* (impl:make-mutex :name "Studio jobs"))
(defvar *jobs* (object))

(defun rows (session draft)
  (let* ((state (s::manifest (a::session-dir session)))
         (row (a::owned session state draft)))
    (loop for item across (field row "evidence")
          when (uiop:string-prefix-p "check/" (field item "label")) collect item)))

(defun findings (session draft)
  "List up to 32 recent completed check handles in a session-owned draft."
  (a::authorize session "inspect")
  (let ((items (reverse (rows session draft))))
    (object "evidence" (coerce (subseq items 0 (min (length items) 32)) 'vector))))

(defun job-key (session draft job)
  (o:content-id (vector (a::session-id session) draft job)))

(defun job-status (session draft job)
  "Read live progress or a verified result after reconnecting."
  (a::authorize session "evaluate")
  (let ((entry (impl:with-mutex (*lock*) (gethash (job-key session draft job) *jobs*))))
    (if entry (impl:with-mutex (*lock*) (c::copy-data entry))
        (let ((item (find (concatenate 'string "check/" job) (rows session draft)
                          :key (lambda (x) (field x "label")) :test #'equal)))
          (unless item (c::reject "unknown-job" "job" "Job unavailable or interrupted. Run the check again."))
          (object "job" job "status" "complete" "evidence" item
                  "result" (json:parse (babel:octets-to-string
                                       (s:read-evidence (a::session-dir session) item)
                                       :encoding :utf-8)))))))

(defun cancel-job (session draft job)
  "Request cancellation before a job starts publishing evidence."
  (a::authorize session "evaluate")
  (impl:with-mutex (*lock*)
    (let ((entry (gethash (job-key session draft job) *jobs*)))
      (unless entry (c::reject "unknown-job" "job" "This job is not running."))
      (when (equal "running" (field entry "status")) (setf (gethash "status" entry) "cancelled"))
      (c::copy-data entry))))

(defun simulate (draft args entry)
  (let* ((doc (validate (c:project draft))) (scene (field args "scene"))
         (world (instantiate doc scene)) (ticks (field args "ticks" 0))
         (target (field args "trigger")) (paths (field args "observe" #())))
    (when target
      (unless (locate world target) (error "Unknown trigger target"))
      (trigger world target))
    (dotimes (i ticks)
      (impl:with-mutex (*lock*)
        (unless (equal "running" (field entry "status")) (return-from simulate nil))
        (setf (gethash "tick" entry) i))
      (advance world 1/120))
    (object "check" "scene/validate-and-step" "version" 1 "root" (c::draft-root draft)
            "scene" scene "ticks" ticks "hz" 120 "trigger" (or target "") "actors" (length (world-actors world))
            "observations"
            (map 'vector
                 (lambda (path)
                   (let ((actor (or (locate world path) (error "Unknown observed actor"))))
                     (object "path" path "kind" (actor-kind actor) "state" (actor-state actor))))
                 paths))))

(defun seek-frame (session id job tick)
  "Reconstruct a tick of a completed scene scenario on its original draft root.
Check the terminal observation first. This returns simulation state only."
  (a::authorize session "evaluate")
  (let* ((draft (a:owned-draft session id)) (status (job-status session id job))
         (end (field status "result")))
    (unless (and end (equal (field end "check") "scene/validate-and-step") (eql (field end "version") 1)
                 (equal (field end "root") (c::draft-root draft)))
      (c::reject "stale-check" "job" "Use a completed check on the current draft revision."))
    (unless (and (integerp tick) (<= 0 tick (field end "ticks")))
      (c::reject "limit" "tick" "Choose a tick within this job."))
    (let* ((target (field end "trigger")) (entry (object "status" "running"))
           (args (object "scene" (field end "scene") "ticks" (field end "ticks")
                         "observe" (map 'vector (lambda (row) (field row "path")) (field end "observations")))))
      (when (plusp (length target)) (setf (gethash "trigger" args) target))
      (handler-case
          (lisp-graphics/implementation:with-timeout 5
            (unless (equal (o:encode end) (o:encode (simulate draft args entry)))
              (c::reject "divergence" "job" "The terminal observation changed. Run the scenario again."))
            (setf (gethash "ticks" args) tick)
            (let ((out (simulate draft args entry)))
              (a::authorize session "evaluate")
              (setf (gethash "capability" out) "replay" (gethash "job" out) job)
              out))
        (lisp-graphics/implementation:timeout () (c::reject "limit" "job" "Replay exceeded five seconds."))))))

(defun work (session draft args entry)
  (handler-case
      (let ((result (lisp-graphics/implementation:with-timeout 5 (simulate draft args entry))))
        (impl:with-mutex (*lock*)
          (unless (and result (equal "running" (field entry "status"))) (return-from work))
          (setf (gethash "status" entry) "recording"))
        (let ((bytes (o:octets (o:encode result))))
          (when (> (length bytes) 32768) (error "Too many observations"))
          (let ((item (a:with-scope (session)
                        (s:archive-evidence (a::session-dir session) draft
                                            (concatenate 'string "check/" (field entry "job")) bytes))))
            (impl:with-mutex (*lock*)
              (setf (gethash "status" entry) "complete" (gethash "result" entry) result
                    (gethash "tick" entry) (field result "ticks") (gethash "evidence" entry) item)))))
    ((or error lisp-graphics/implementation:timeout) (e)
      (impl:with-mutex (*lock*)
        (unless (equal "cancelled" (field entry "status"))
          (setf (gethash "status" entry) "failed"
                (gethash "problem" entry)
                (if (typep e 'c:operation-error) (c:error-data e)
                    (object "code" "check-failed" "message"
                            "Check failed. Verify scene, trigger and observed IDs or reduce the work."))))))))

(defun start-job (session args)
  "Check a private draft at its exact context. Simulate at most 600 ticks
in a fresh world. Completed reports are durable evidence on that revision."
  (a::authorize session "evaluate")
  (let* ((ctx (field args "context")) (id (field ctx "draft"))
         (draft (a:owned-draft session id)) (job (c::token))
         (entry (object "draft" id "job" job "status" "running" "tick" 0))
         (paths (field args "observe" #())))
    (c::check-stamp draft ctx)
    (unless (and (typep (field args "ticks" 0) '(integer 0 600)) (vectorp paths)
                 (not (stringp paths)) (<= (length paths) 16) (every #'stringp paths))
      (c::reject "limit" "ticks" "Use 0 to 600 ticks and up to 16 actor IDs."))
    (impl:with-mutex (*lock*)
      (when (>= (loop for item being the hash-values of *jobs*
                      count (member (field item "status") '("running" "recording") :test #'equal)) 2)
        (c::reject "busy" "job" "Wait for a check to finish."))
      (when (>= (hash-table-count *jobs*) 64)
        (loop for key being the hash-keys of *jobs* using (hash-value item)
              unless (member (field item "status") '("running" "recording") :test #'equal)
                do (remhash key *jobs*) (return)))
      (setf (gethash (job-key session id job) *jobs*) entry))
    (impl:make-thread (lambda () (work session draft args entry)) :name "Studio scene check")
    (object "job" job "draft" id "root" (c::draft-root draft))))
