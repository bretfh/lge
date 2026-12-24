(defpackage #:lisp-graphics/studio/drafts
  (:use #:cl #:lisp-graphics/scene)
  (:local-nicknames (#:m #:lisp-graphics/studio/model) (#:s #:lisp-graphics/studio/store)
                    (#:c #:lisp-graphics/studio/core) (#:o #:lisp-graphics/studio/objects)
                    (#:r #:lisp-graphics/studio/review) (#:json #:com.inuoe.jzon))
  (:import-from #:spinneret #:with-html #:with-html-string)
  (:documentation "Draft selection and review controls for revision-enabled Studio sessions.")
  (:export #:resume #:action-p #:handle))
(in-package #:lisp-graphics/studio/drafts)

(defun resume (directory import)
  "Resume Working at DIRECTORY or initialize it from the project returned
by IMPORT. Loading an existing store never reads the original v1 project."
  (let ((dir (uiop:ensure-directory-pathname (merge-pathnames directory))))
    (multiple-value-bind (store warning)
        (if (or (probe-file (merge-pathnames "HEAD" dir)) (probe-file (merge-pathnames "PREVIOUS" dir)))
            (s:open-store dir)
            (s:create-store dir (funcall import)))
      (let* ((working (s:checkout store))
             (m:*work* (m:start-work (c:project working) (s:revision store))))
        (setf (m::store m:*work*) store (m:writer m:*work*) working
              (m:saved m:*work*) (o:content-id (s:published store)))
        (m:note (or warning (if (m:dirty-p) "Restored unpublished Working edits. Open Drafts to review."
                                "Working restored. Open Drafts for private proposals.")))
        m:*work*))))

(defun activate (draft)
  (let* ((w m:*work*) (store (m::store w)) (state (s::manifest store))
         (row (s::check-writer state draft))
         (private (unless (equal (s:draft-id draft) (field state "working")) (field row "owner"))))
    (when (field row "agent") (error "Review submitted proposals from Working."))
    (setf (m:writer w) draft (m::private-name w) private
          (m:saved w) (o:content-id (s:published store (field state "published")))
          (m::comparison w) nil (m::decisions w) nil)
    (m::refresh-view)
    (m:note (if private "Private draft. Edits are journaled. Switch to Working to review."
                "Working draft. Save publishes this revision."))))

(defun short-id (text) (subseq text 0 10))

(defun action (op label &optional key primary)
  (with-html
    (:button :type "button" :data-act op :data-key key :class (when primary "apply") label)))

(defun list-dialog (dir draft)
  (let* ((state (s::manifest dir)) (main (field state "working"))
         (working (equal main (s:draft-id draft))))
    (with-html-string
      (:div :class "drafts"
        (:h2 "Drafts")
        (:p "Every edit is journaled. Save publishes Working. Other drafts stay private.")
        (:p "Published " (:code (short-id (field state "published"))))
        (:table
          (:thead (:tr (:th "Draft") (:th "Base") (:th "Head") (:th "State") (:th "Actions")))
          (:tbody
            (loop for id in (cons main (remove main (loop for k being the hash-keys of (field state "drafts")
                                                           collect k) :test #'equal))
                  for row = (s::entry state id) for here = (equal id (s:draft-id draft))
                  for open = (equal "open" (field row "status")) do
              (:tr
                (:td (:b (field row "owner")) (unless (equal id main) (:br) (:code (short-id id))))
                (:td (:code (short-id (field row "base"))))
                (:td (:code (short-id (field row "root"))))
                (:td (cond (here "Current") ((not open) (field row "status"))
                           ((field row "submitted") "Submitted") ((field row "agent") "In progress")
                           (t "Open")))
                (:td (when open
                       (unless (field row "agent")
                         (action "switch-draft" (if here "Reload" "Open") id))
                       (when (and working (not here) (or (not (field row "agent")) (field row "submitted")))
                         (action "compare-draft" "Review" id))))))))
        (when working
          (:form :data-submit "fork-draft"
            (:input :id "name" :required t :placeholder "Private draft name" :maxlength 80)
            (:button :type "submit" :id "fork" :class "apply" "Create from Working")))
        (when (field state "sessions")
          (:h3 "Agent sessions")
          (loop for grant being the hash-values of (field state "sessions") do
            (:div :class "bar"
              (:b (field grant "label")) (:code (short-id (field grant "id")))
              (:small (format nil "~{~A~^, ~}" (coerce (field grant "permissions") 'list)))
              (:div :class "fill")
              (cond ((field grant "revoked") (:small "Revoked"))
                    ((<= (field grant "expires") (get-universal-time)) (:small "Expired"))
                    (t (action "revoke-session" "Revoke" (field grant "id")))))))
        (:footer (action "cancel-modal" "Close"))))))

(defun display (item)
  (if (zerop (field item "present")) "(unset)"
      (let ((text (o:encode (field item "value"))))
        (if (> (length text) 80)
            (format nil "~A... (~D characters)" (subseq text 0 65) (length text))
            text))))

(defun groups (review)
  (remove-duplicates (map 'list (lambda (row) (field row "group")) (field review "changes")) :test #'equal))

(defun field-label (row)
  (let* ((path (field row "path")) (text (format nil "~{~A~^ / ~}" (coerce path 'list)))
         (doc (m:document m:*work*)))
    (with-html
      (if (and (= (length path) 4) (not (equal "blocked" (field row "status"))))
          (let* ((node (c::target-node doc (aref path 0) (aref path 1)))
                 (key (aref path 3))
                 (unit (ignore-errors (field (field (c::resolved doc (aref path 0) (aref path 1) key)
                                                    "schema") "unit"))))
            (:b :title text (field node "name") " / " (string-capitalize key))
            (:br) (:small (aref path 0) " / " (aref path 1)
                          (when (and unit (plusp (length unit))) "   " unit)))
          text))))

(defun choice-control (key group blocked conflict change)
  (let* ((value (field (field (aref group 0) "proposed") "value"))
         (editable (and (= 1 (length group)) (not blocked) (numberp value)))
         (decision (when change (field (field change "decisions") key))))
    (with-html
      (cond
        (decision (if (hash-table-p decision)
                      (format nil "Use ~A" (o:encode (field decision "value")))
                      (string-capitalize decision)))
        (t
         (:select :data-group key :aria-label "Decision"
           (when (and conflict (not blocked)) (:option :value "" "Choose..."))
           (unless blocked (:option :value "take" "Take"))
           (:option :value "keep" "Keep Working")
           (when editable (:option :value "edit" "Edit value...")))
         (when editable
           (:input :type "number" :step "any" :id (concatenate 'string "edit-" key)
                   :aria-label "Replacement" :value (o:encode value))))))))

(defun report (item proposed)
  "Render a small archived check as escaped text. Keep earlier checks distinct from this proposal."
  (let ((dir (m::store m:*work*)) (label (field item "label")))
    (with-html
      (if (and dir (uiop:string-prefix-p "check/" label) (<= (field item "bytes") 32768))
          (:details
            (:summary (if (equal proposed (field item "root")) "Check on proposal" "Check on earlier revision")
                      " / " (:code (short-id (field item "root"))))
            (:pre (handler-case
                      (let* ((bytes (s:read-evidence dir item))
                             (data (json:parse (sb-ext:octets-to-string bytes :external-format :utf-8))))
                        (json:stringify data :pretty t))
                    (error () "This report could not be read or verified.")))
            (:small label "  " (:code (field item "hash"))))
          (:p label "  " (:code (field item "hash")))))))

(defun review-dialog (review &optional change)
  (let* ((token (o:content-id review)) (rows (field review "changes")))
    (with-html-string
      (:div :class "drafts palette"
        (:h2 (if change "Apply to Working?" "Review changes") " / " (field review "owner"))
        (:p "Base " (:code (short-id (field review "base"))) "   Working "
            (:code (short-id (field review "current"))) "   Proposal " (:code (short-id (field review "proposed"))))
        (loop for item across (field review "evidence") do (report item (field review "proposed")))
        (when (zerop (length rows)) (:p "This draft has no changes."))
        (when change
          (:p "All scenes validated. Apply the selected changes as one undoable edit and close this proposal. "
              "Unselected edits remain in its history. Save publishes separately."))
        (:table
          (:thead (:tr (:th "Subject / field") (:th "Base") (:th "Working") (:th "Proposed") (:th "Decision")))
          (:tbody
            (dolist (key (groups review))
              (let* ((group (remove-if-not (lambda (row) (equal key (field row "group"))) rows))
                     (blocked (find "blocked" group :key (lambda (row) (field row "status")) :test #'equal))
                     (conflict (find "conflict" group :key (lambda (row) (field row "status")) :test #'equal)))
                (loop for row across group for i from 0 do
                  (:tr :class (when (or blocked conflict) "conflict")
                    (:td (field-label row)
                         (when (plusp (length (field row "reason"))) (:br) (:small (field row "reason"))))
                    (dolist (k '("base" "current" "proposed")) (:td (display (field row k))))
                    (when (zerop i)
                      (:td :rowspan (length group)
                        (choice-control key group blocked conflict change)
                        (when (> (length group) 1) (:small "Linked changes"))))))))))
        (:footer
          (action "cancel-modal" "Cancel")
          (if change
              (action "apply-review" "Apply to Working" token t)
              (progn
                (action "reject-draft" "Reject proposal" token)
                (when (plusp (length rows)) (action "check-review" "Check combination" token t)))))))))

(defun action-p (op)
  "Return true for a draft or proposal command."
  (member op '("drafts" "switch-draft" "fork-draft" "compare-draft" "check-review"
               "apply-review" "reject-draft" "revoke-session") :test #'equal))

(defun handle (req)
  "Process a revision control action. Return a modal or NIL for a full refresh."
  (let* ((w m:*work*) (dir (m::store w)) (draft (m:writer w)) (review (m::comparison w))
         (op (field req "op")) (key (field req "key")))
    (unless dir (error "Start Studio with LGE_STORE for private drafts."))
    (when (m:gesture w) (error "Finish your gesture before switching drafts."))
    (when (field req "context") (c::check-stamp draft (field req "context")))
    (cond
      ((equal op "drafts") (object "modal" (list-dialog dir draft)))
      ((equal op "revoke-session")
       (lisp-graphics/studio/sessions:revoke dir key)
       (object "modal" (list-dialog dir draft)))
      ((equal op "switch-draft") (activate (s:checkout dir key)) nil)
      ((equal op "fork-draft")
       (when (m::private-name w) (error "Create private drafts from Working."))
       (activate (s:fork dir (field req "name") :root (c::draft-root draft))) nil)
      ((equal op "compare-draft")
       (setf (m::decisions w) nil (m::comparison w) (r:compare-draft dir draft key))
       (object "modal" (review-dialog (m::comparison w))))
      ((not (and review (equal key (o:content-id review)))) (error "Open this review again."))
      ((equal op "check-review")
       (setf (m::decisions w) nil)
       (let ((choices (field req "choices")))
         (dolist (group (groups review))
           (let ((decision (field choices group)))
             (cond ((hash-table-p decision)
                    (setf (gethash "value" decision) (c::number-input (field decision "value") group)))
                   ((not (member decision '("take" "keep") :test #'equal))
                    (error "Choose Take, Keep Working or Edit value for each conflict.")))))
         (multiple-value-bind (preview change) (r:preview-review dir draft review choices)
           (declare (ignore preview))
           (setf (m::decisions w) choices)
           (object "modal" (review-dialog review change)))))
      (t
       (if (equal op "apply-review")
           (progn
             (unless (m::decisions w) (error "Check the combined changes first."))
             (r:accept-review dir draft review (m::decisions w))
             (m::refresh-view)
             (m:note "Applied to Working. Undo reverses the entire change."))
           (progn
             (s:reject-draft dir (field review "draft") (field review "proposal"))
             (m:note "Proposal closed. Its evidence was retained.")))
       (setf (m::comparison w) nil (m::decisions w) nil)
       nil))))
