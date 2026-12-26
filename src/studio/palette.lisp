(defpackage #:lisp-graphics/studio/palette
  (:use #:cl #:lisp-graphics/scene)
  (:local-nicknames (#:m #:lisp-graphics/studio/model) (#:c #:lisp-graphics/studio/core)
                    (#:live #:lisp-graphics/studio/live) (#:json #:com.inuoe.jzon))
  (:import-from #:spinneret #:with-html #:with-html-string)
  (:documentation "Action palette, source navigation and recording for the current selection.")
  (:export #:action-p #:handle))
(in-package #:lisp-graphics/studio/palette)

(defun action (op label &optional key primary)
  (with-html
    (:button :type "button" :data-act op :data-key key :class (when primary "apply") label)))

(defun target ()
  (let ((w m:*work*))
    (format nil "~A / ~A   (~A / ~A)" (m:label-of (m:active)) (m:label-of (m:node))
            (m:scene-id w) (m:selected w))))

(defun summary (value)
  (let ((text (json:stringify value :pretty t)))
    (if (> (length text) 4096) (concatenate 'string (subseq text 0 4096) "...") text)))

(defun disabled (id)
  (cond ((and (equal id "scene/add-figure") (not (rig-info))) "Load a rig with LGE_RIG")
        ((and (member id '("scene/key-joint" "scene/unkey-joint" "scene/set-phase") :test #'equal)
              (not (and (rig-info) (equal (m:kind (m:node)) (field (rig-info) "kind")))))
         "Select a rigged figure")
        ((and (member id '("scene/delete" "scene/duplicate" "scene/reparent") :test #'equal)
              (not (field (m:node) "parent"))) "Select a child node")))

(defun index-dialog ()
  (with-html-string
    (:div :class "drafts palette"
      (:div :class "bar" (:h2 "Actions") (:div :class "fill")
        (action "inspect-node" "Inspect selection") (action "record" "Record history"))
      (:p (target))
      (:input :type "search" :id "filter-actions" :placeholder "Filter operations by name or help")
      (:div :class "action-list scroll"
        (loop for op across (c:operations) for id = (field op "id") for reason = (disabled id) do
          (:button :data-act "prepare-operation" :data-key id :disabled reason
                   :title (or reason (field op "help"))
            (:code id) (:span (or reason (field op "help"))))))
      (when (plusp (length (live:image-changes)))
        (:p "Only in this Lisp image   " (format nil "~{~A~^, ~}" (coerce (live:image-changes) 'list))))
      (:footer (action "cancel-modal" "Close")))))

(defun input-dialog (id)
  (let ((op (c:describe-operation id)))
    (with-html-string
      (:div :class "drafts palette"
        (:h2 id) (:p (target)) (:p (field op "help"))
        (:p "JSON inputs. Check the example against your selection before applying.")
        (:textarea :id "op-inputs" :rows 6 :spellcheck "false" (summary (field op "example")))
        (:footer (action "palette" "Back") (action "cancel-modal" "Cancel")
                 (action "preview-operation" "Preview" id t))))))

(defun preview-dialog (id text context)
  (let* ((w m:*work*) (draft (m:writer w)) (input (json:parse text))
         (req (c:make-request draft id (m:scene-id w) (m:selected w) input :context context))
         (change (field (c:preview draft req) "change")))
    (setf (m::pending-operation w) req)
    (with-html-string
      (:div :class "drafts palette"
        (:h2 "Preview / " id) (:p (target))
        (:pre (summary change))
        (:footer (action "cancel-modal" "Cancel")
                 (action "apply-operation" "Apply once" (field req "request") t))))))

(defun apply-pending (key)
  (let* ((w m:*work*) (req (m::pending-operation w)))
    (unless (and req (equal key (field req "request")) (equal (m:scene-id w) (field req "scene"))
                 (equal (m:selected w) (field req "node")))
      (error "Preview the current selection again."))
    (let* ((receipt (c:commit (m:writer w) req))
           (change (field receipt "change")) (scene (field change "resultScene")))
      (setf (m::pending-operation w) nil)
      (when (and scene (not (equal scene (m:scene-id w)))) (m:open-scene scene))
      (when (field change "resultNode") (m:select-node (field change "resultNode")))
      (m::refresh-view)
      (m:note (field change "label")))))

(defun inspect-dialog ()
  (let* ((w m:*work*) (data (live:inspect-node (m:writer w) (m:scene-id w) (m:selected w))))
    (with-html-string
      (:div :class "drafts palette"
        (:h2 (target)) (:p "Effective fields / " (field data "kind"))
        (:table
          (:thead (:tr (:th "Property") (:th "Value") (:th "Unit") (:th "Origin")))
          (:tbody
            (loop for prop across (field data "properties") do
              (:tr (:td (field prop "key")) (:td (summary (field prop "value")))
                   (:td (field (field prop "schema") "unit")) (:td (field prop "origin"))))))
        (:details (:summary "Authored JSON") (:pre (summary (field data "authored"))))
        (:footer (action "palette" "Back") (action "cancel-modal" "Close"))))))

(defun symbol-key (sym)
  (when (and sym (symbolp sym) (symbol-package sym)
             (uiop:string-prefix-p "LISP-GRAPHICS/" (package-name (symbol-package sym))))
    (string-downcase (format nil "~A:~A" (package-name (symbol-package sym)) sym))))

(defun source-dialog (key)
  (let* ((pos (position #\: key)) (pkg (and pos (find-package (string-upcase (subseq key 0 pos)))))
         (sym (when pkg (find-symbol (string-upcase (subseq key (1+ pos))) pkg))))
    (unless (and (symbol-key sym) (fboundp sym)) (error "Unknown engine function"))
    (let ((source (live:definition sym))
          (names (remove nil (mapcar #'symbol-key (live:callers sym)))))
      (with-html-string
        (:div :class "drafts palette"
          (:h2 key)
          (if source
              (progn (:p "src/" (field source "file") "   line " (field source "line"))
                     (:pre (field source "excerpt")))
              (:p "No local source location recorded by the compiler."))
          (:h3 "Known callers")
          (if names (dolist (name names) (action "browse-symbol" name name))
              (:p "No named callers recorded. Inlining can hide uses."))
          (:footer (action "cancel-modal" "Close")))))))

(defun recorder ()
  (with-html-string
    (:div :class "drafts palette"
      (:h2 "Record recent edits")
      (:p "Use consecutive property, name, phase or joint edits on one node. Replay targets your selection.")
      (loop for row in (m:past m:*work*) for i from 1 to 8 do (:div i ". " (field (c:entry-record row) "label")))
      (:label "Tool name" (:input :id "name" :value "adjust" :maxlength 48))
      (:label "Number of edits" (:input :id "record-count" :type "number" :value 1 :min 1 :max 32))
      (:label "Expose first input as a parameter (optional)"
        (:input :id "record-port" :placeholder "value"))
      (:footer (action "cancel-modal" "Cancel") (action "install-recording" "Add to Actions" nil t)))))

(defun install-recording (req)
  (let* ((port (field req "port"))
         (record (live:record-tool (m:writer m:*work*) (m:num (field req "count")) (field req "name")
                   :bindings (when (plusp (length port)) (list (list 0 port port)))))
         (id (live:install-tool record)))
    (with-html-string
      (:div :class "drafts palette"
        (:h2 "Added " id)
        (:p "Only in this Lisp image. Copy this JSON to reuse it with lisp-graphics/studio/live:install-tool.")
        (:textarea :readonly t :rows 9 (json:stringify record :pretty t))
        (:footer (action "palette" "Actions") (action "cancel-modal" "Close"))))))

(defun action-p (op)
  "Recognize developer-side palette actions."
  (member op '("palette" "prepare-operation" "preview-operation" "apply-operation"
               "inspect-node" "browse-symbol" "record" "install-recording") :test #'equal))

(defun handle (req)
  "Render the next dialog or commit an explicitly previewed action."
  (let ((op (field req "op")) (key (field req "key")) (w m:*work*))
    (when (m:gesture w) (error "Finish the gesture first"))
    (unless (equal op "apply-operation") (setf (m::pending-operation w) nil))
    (when (member op '("preview-operation" "apply-operation" "install-recording") :test #'equal)
      (let ((ctx (field req "context")))
        (unless (and ctx (equal (field ctx "scene") (m:scene-id w)) (equal (field ctx "node") (m:selected w)))
          (error "Refresh the selection first"))
        (c::check-stamp (m:writer w) ctx)))
    (if (equal op "apply-operation")
        (progn (apply-pending key) nil)
        (object "modal"
          (cond ((equal op "palette") (index-dialog))
                ((equal op "prepare-operation") (input-dialog key))
                ((equal op "preview-operation") (preview-dialog key (field req "value") (field req "context")))
                ((equal op "inspect-node") (inspect-dialog))
                ((equal op "browse-symbol") (source-dialog key))
                ((equal op "record") (recorder))
                (t (install-recording req)))))))
