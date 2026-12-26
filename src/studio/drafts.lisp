(defpackage #:lisp-graphics/studio/drafts
  (:use #:cl #:lisp-graphics/scene)
  (:local-nicknames (#:m #:lisp-graphics/studio/model) (#:s #:lisp-graphics/studio/store) (#:c #:lisp-graphics/studio/core)
                    (#:o #:lisp-graphics/studio/objects) (#:r #:lisp-graphics/studio/review))
  (:documentation "Private drafts of a scene project, and proposals reviewed against the working one.")
  (:export #:resume #:switch #:fork #:drafts #:compare #:check #:accept #:reject #:close-review #:groups))
(in-package #:lisp-graphics/studio/drafts)

(defun resume (directory import)
  "Open the drafts kept in DIRECTORY, or start keeping them with the project IMPORT returns."
  (let ((dir (uiop:ensure-directory-pathname (merge-pathnames directory))))
    (multiple-value-bind (store warning)
        (if (or (probe-file (merge-pathnames "HEAD" dir)) (probe-file (merge-pathnames "PREVIOUS" dir)))
            (s:open-store dir)
            (s:create-store dir (funcall import)))
      (let* ((working (s:checkout store)) (m:*work* (m:start-work (c:project working) (s:revision store))))
        (setf (m::store m:*work*) store (m:writer m:*work*) working (m:saved m:*work*) (o:content-id (s:published store)))
        (m:note (or warning (if (m:dirty-p) "Restored edits that were never saved." "Restored the working draft.")))
        m:*work*))))

(defun drafts ()
  "The working draft and then the others, as the store keeps them."
  (let* ((state (s::manifest (m::store m:*work*))) (main (field state "working")))
    (sort (loop for id being the hash-keys of (field state "drafts") collect (s::entry state id))
          (lambda (a b) (and (equal main (field a "id")) (not (equal main (field b "id"))))))))

(defun switch (id)
  "Edit draft ID from now on."
  (let* ((w m:*work*) (store (m::store w)) (draft (s:checkout store id)) (state (s::manifest store)) (row (s::check-writer state draft))
         (private (unless (equal id (field state "working")) (field row "owner"))))
    (when (m:gesture w) (error "Finish the change in hand first"))
    (when (field row "agent") (error "Review an agent's proposal from the working draft"))
    (setf (m:writer w) draft (m::private-name w) private (m:saved w) (o:content-id (s:published store (field state "published"))))
    (close-review)
    (m::refresh-view)
    (m:note (if private (format nil "Editing ~A. Nobody else sees it until you review it." private) "Editing the working draft."))))
(defun fork (name)
  "Start a private draft called NAME from the working one."
  (when (m::private-name m:*work*) (error "Start private drafts from the working one"))
  (switch (s:draft-id (s:fork (m::store m:*work*) name :root (c::draft-root (m:writer m:*work*))))))

(defun close-review ()
  "Leave the review without deciding anything."
  (setf (m::comparison m:*work*) nil (m::decisions m:*work*) nil))
(defun compare (id)
  "Review draft ID against the working one."
  (setf (m::decisions m:*work*) nil (m::comparison m:*work*) (r:compare-draft (m::store m:*work*) (m:writer m:*work*) id)))
(defun groups (review)
  "The changes of REVIEW in lists that are decided together."
  (let ((names (remove-duplicates (map 'list (lambda (row) (field row "group")) (field review "changes")) :test #'equal :from-end t)))
    (loop for name in names collect (cons name (coerce (remove name (field review "changes") :key (lambda (row) (field row "group")) :test-not #'equal) 'list)))))
(defun check (decisions)
  "Try DECISIONS, a table from group to take, keep or an object with a value, and keep them for ACCEPT."
  (r:preview-review (m::store m:*work*) (m:writer m:*work*) (m::comparison m:*work*) decisions)
  (setf (m::decisions m:*work*) decisions))
(defun accept ()
  "Put the checked choices into the working draft as one change."
  (let ((w m:*work*))
    (unless (m::decisions w) (error "Check the changes first"))
    (r:accept-review (m::store w) (m:writer w) (m::comparison w) (m::decisions w))
    (close-review) (m::refresh-view)
    (m:note "Accepted. Undo takes the whole change back.")))
(defun reject ()
  "Close the proposal under review without taking it."
  (let ((review (m::comparison m:*work*)))
    (s:reject-draft (m::store m:*work*) (field review "draft") (field review "proposal"))
    (close-review)
    (m:note "Rejected. The proposal stays in the history.")))
