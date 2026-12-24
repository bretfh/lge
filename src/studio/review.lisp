(defpackage #:lisp-graphics/studio/review
  (:use #:cl #:lisp-graphics/scene)
  (:local-nicknames (#:o #:lisp-graphics/studio/objects) (#:c #:lisp-graphics/studio/core)
                    (#:s #:lisp-graphics/studio/store) (#:bt #:bordeaux-threads))
  (:documentation "Review private drafts against the current developer draft.")
  (:export #:compare-draft #:preview-review #:accept-review))
(in-package #:lisp-graphics/studio/review)

(defun same (a b)
  (or (eq a b)
      (and (numberp a) (numberp b) (= a b))
      (and (not (eq a :absent)) (not (eq b :absent)) (equal (o:encode a) (o:encode b)))))

(defun ids (seq)
  (map 'vector (lambda (x) (field x "id")) seq))

(defun by-id (seq id)
  (find id seq :key (lambda (x) (field x "id")) :test #'equal))

(defun changed (a b keys)
  (some (lambda (key) (not (same (field a key :absent) (field b key :absent)))) keys))

(defun dependency (base current scene node key)
  (when node
    (let ((before (field (by-id (field base "scenes") scene) "nodes"))
          (now (field (by-id (field current "scenes") scene) "nodes")))
      (loop for id = node then (field a "parent") while id
            for a = (by-id before id) for b = (by-id now id)
            do (when (or (null b) (changed a b '("parent" "source" "type" "asset")))
                 (return-from dependency "Hierarchy or asset changed"))
               (when (and (field a "source")
                          (not (same (by-id (field base "scenes") (field a "source"))
                                     (by-id (field current "scenes") (field a "source")))))
                 (return-from dependency "Source scene changed"))
               (when (and (member key '("keys" "phase" "clip") :test #'equal)
                          (changed (field a "props") (field b "props") '("clip" "phase" "keys")))
                 (return-from dependency "Animation timing or joint keys changed"))))))

(defun display-value (v)
  (if (eq v :absent) (object "present" 0) (object "present" 1 "value" v)))

(defun changes (base current proposed)
  "Return pairs of display rows and setters over a detached copy of CURRENT.
Array members match by stable ID. Treat membership, order and links as one
dependency group. Never apply an array patch by numeric index."
  (let ((patches nil) (structure nil))
    (labels
        ((add (path old live new reason blocked callback)
           (unless (same old new)
             (let* ((status (cond (blocked "blocked") ((same live new) "same")
                                  ((or reason (not (same live old))) "conflict") (t "ready")))
                    (row (object "path" (coerce path 'vector)
                                 "base" (display-value old) "current" (display-value live)
                                 "proposed" (display-value new) "status" status
                                 "reason" (or reason (if (equal status "conflict") "Both edited this value" "")))))
               (push (cons row callback) patches))))
         (fields (b w p path skip scene node)
           (dolist (key (sort (remove-duplicates
                               (append (loop for k being the hash-keys of b collect k)
                                       (loop for k being the hash-keys of p collect k)) :test #'equal)
                              #'string<))
             (unless (member key skip :test #'equal)
               (let ((old (field b key :absent)) (new (field p key :absent))
                     (live (if w (field w key :absent) :absent)) (k key))
                 (unless (same old new)
                   (when (member key '("parent" "source" "target" "type" "entry") :test #'equal)
                     (setf structure t))
                   (add (append path (list key)) old live new
                        (if w (dependency base current scene node key) "Target was deleted")
                        (null w)
                        (lambda (value)
                          (if (eq value :default)
                              (if (eq new :absent) (remhash k w) (setf (gethash k w) new))
                              (setf (gethash k w) value)))))))))
         (members (b w p key path visit)
           (let* ((old (field b key)) (live (and w (field w key))) (new (field p key))
                  (before (ids old)) (now (ids live)) (after (ids new)))
             (unless (same before after)
               (setf structure t)
               (let ((collision
                       (or (not (same before now))
                           (loop for id across before
                                 thereis (and (not (find id after :test #'equal))
                                              (not (same (by-id old id) (by-id live id))))))))
                 (add (append path (list key)) before now after
                      (when collision "Membership changed or a deleted object was edited. Rebase this proposal.")
                      collision
                      (lambda (value)
                        (declare (ignore value))
                        (setf (gethash key w)
                              (map 'vector (lambda (id) (or (by-id live id) (by-id new id))) after))))))
             (loop for id across before for target = (by-id new id) when target
                   do (funcall visit id (by-id old id) (by-id live id) target))))
         (scene-fields (scene b w p)
           (fields b w p (list scene) '("nodes") scene nil)
           (members b w p "nodes" (list scene)
             (lambda (id a live n)
               (fields a live n (list scene id) '("props") scene id)
               (fields (field a "props") (and live (field live "props")) (field n "props")
                       (list scene id "props") nil scene id)))))
      (fields base current proposed nil '("scenes") nil nil)
      (members base current proposed "scenes" nil #'scene-fields)
      (dolist (pair patches)
        (let* ((row (car pair)) (path (field row "path")) (n (length path)))
          (setf (gethash "group" row)
                (cond (structure "structure")
                      ((and (= n 4) (member (aref path 3) '("clip" "phase" "keys") :test #'equal))
                       (o:content-id (vector (aref path 0) (aref path 1) "animation")))
                      (t (o:content-id path))))))
      (nreverse patches))))

(defun plan (dir working id)
  (let* ((state (s::manifest dir)) (work (s::check-writer state working)) (offer (s::active state id)))
    (when (and (field offer "agent") (not (field offer "submitted")))
      (c::reject "not-submitted" "draft" "This agent is still preparing its proposal."))
    (unless (and (equal (field state "working") (field work "id")) (not (equal id (field work "id"))))
      (c::reject "private-draft" "draft" "Compare a private proposal against Working."))
    (let* ((candidate (c::copy-data (c::draft-document working)))
           (patches (changes (s:published dir (field offer "base")) candidate
                             (s:published dir (field offer "root")))))
      (values (object "draft" id "owner" (field offer "owner") "proposal" (o:content-id offer)
                      "working" (o:content-id work) "base" (field offer "base") "current" (field work "root")
                      "proposed" (field offer "root") "evidence" (field offer "evidence")
                      "changes" (map 'vector #'car patches))
              patches candidate))))

(defun compare-draft (dir working id)
  "Read the base, current and proposed values for private draft ID in DIR.
Rows sharing a group must be decided together. Keep the result for review."
  (bt:with-lock-held ((c::draft-lock working))
    (values (plan dir working id))))

(defun combine (dir working review decisions)
  (multiple-value-bind (fresh patches candidate) (plan dir working (field review "draft"))
    (unless (same fresh review)
      (c::reject "stale-review" "proposal" "The reviewed changes are out of date. Compare again."))
    (let ((applied nil) (groups (object)))
      (dolist (pair patches) (incf (gethash (field (car pair) "group") groups 0)))
      (loop for key being the hash-keys of decisions
            unless (field groups key) do (c::reject "unknown-group" key "Unknown change group."))
      (dolist (pair patches)
        (let* ((row (car pair)) (key (field row "group")) (status (field row "status"))
               (choice (field decisions key)) (custom (hash-table-p choice)))
          (cond
            ((equal choice "keep"))
            ((equal status "blocked") (c::reject "blocked" key (field row "reason")))
            ((and (null choice) (equal status "conflict"))
             (c::reject "conflict" key "Choose keep, take or a replacement value."))
            ((and custom (or (> (field groups key) 1) (equal key "structure")
                             (not (nth-value 1 (field choice "value")))))
             (c::reject "invalid-resolution" key "Use one decision for the entire group."))
            ((not (or custom (null choice) (equal choice "take")))
             (c::reject "invalid-resolution" key "Expected keep, take or a value object."))
            ((or custom (not (equal status "same")))
             (funcall (cdr pair) (if custom (field choice "value") :default))
             (push (field row "path") applied)))))
      (unless applied (c::reject "empty-review" "changes" "No changes to apply."))
      (validate candidate)
      (values candidate
              (object "label" (format nil "Accept ~A" (field fresh "owner"))
                      "operation" "review/accept" "version" 1 "draft" (field fresh "draft")
                      "proposal" (field fresh "proposal") "paths" (coerce applied 'vector)
                      "decisions" decisions)))))

(defun preview-review (dir working review &optional (decisions (object)))
  "Validate and return a detached combined project and change. DECISIONS
maps group IDs to keep, take or an object containing a replacement value.
Unspecified ready rows are taken. Conflicts require an explicit choice."
  (bt:with-lock-held ((c::draft-lock working))
    (c::checked (lambda () (combine dir working review decisions)))))

(defun accept-review (dir working review &optional (decisions (object)))
  "Validate the selected combination again and journal one undoable edit.
Close the proposal in the same transaction. Only STORE:SAVE publishes it."
  (bt:with-lock-held ((c::draft-lock working))
    (c::checked
     (lambda ()
       (multiple-value-bind (doc change) (combine dir working review decisions)
         (let ((s::*accepting* (list (field review "draft") (field review "proposal"))))
           (c::publish working doc change))
         (c::copy-data change))))))
