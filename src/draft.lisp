(defpackage #:lisp-graphics/draft
  (:use #:cl)
  (:documentation "Open a private draft from a project. Propose a property
change, preview it, then commit the same request. Undo and redo advance the
generation. PROJECT returns a detached copy. Nothing here saves a file.")
  (:local-nicknames (#:doc #:lisp-graphics/scene/document))
  (:import-from #:lisp-graphics/studio/core
                #:open-draft #:project #:history #:generation #:context
                #:resolve-property #:preview #:commit #:undo #:redo
                #:operation-error #:error-data #:make-request
                #:operations #:describe-operation #:register-operation)
  (:import-from #:lisp-graphics/studio/documents
                #:reference #:document #:find-subject #:read-property #:apply-change #:compare #:write-document)
  (:export #:reference #:document #:find-subject #:read-property #:apply-change #:compare #:write-document
           #:open-draft #:project #:history #:generation #:context
           #:resolve-property #:propose-property-change #:preview #:commit
           #:undo #:redo #:operation-error #:error-data
           #:make-request #:operations #:describe-operation #:register-operation))
(in-package #:lisp-graphics/draft)

(defun propose-property-change (draft &key scene node property (value nil supplied-p)
                                        unit (expected nil check-p) context)
  "Describe one edit without modifying DRAFT. SCENE and NODE are stable IDs.
UNIT and EXPECTED constrain the edit. Pass CONTEXT captured when editing began
to reject stale input. PREVIEW and COMMIT both validate the operation."
  (check-type scene string)
  (check-type node string)
  (check-type property string)
  (unless supplied-p (error "A property change requires :VALUE"))
  (let ((inputs (doc:object "key" property "value" value)))
    (when unit (setf (gethash "unit" inputs) unit))
    (when check-p (setf (gethash "expected" inputs) expected))
    (make-request draft "scene/set-property" scene node inputs :context context)))
