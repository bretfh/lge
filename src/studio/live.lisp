(defpackage #:lisp-graphics/studio/live
  (:use #:cl #:lisp-graphics/scene)
  (:local-nicknames (#:c #:lisp-graphics/studio/core) (#:o #:lisp-graphics/studio/objects) (#:si #:sb-introspect))
  (:documentation "Developer-only Lisp inspection, semantic recordings and live redefinition.
No source editor or Lisp evaluator is exposed through MCP.")
  (:export #:inspect-node #:definition #:callers #:redefine #:image-changes
           #:record-tool #:recordable-p #:install-tool))
(in-package #:lisp-graphics/studio/live)

(defvar *changes* nil)
(defparameter *source-root* (truename (asdf:system-relative-pathname :lisp-graphics "src/")))

(defun inspect-node (draft scene id)
  "Return the node's authored fields and resolved property values without holding a live reference."
  (let* ((doc (c:project draft)) (n (c::target-node doc scene id))
         (type (if (field n "source")
                   (field (aref (field (find-scene doc (field n "source")) "nodes") 0) "type")
                   (field n "type"))))
    (object "id" id "scene" scene "kind" type "authored" n "properties"
            (map 'vector (lambda (row) (c::resolved doc scene id (aref row 0))) (field (catalogue) type)))))

(defun definition (symbol)
  "Return SBCL source location for a function or macro. Positions may be absent
for generated definitions. Only local LGE source files get a browser excerpt."
  (let* ((fun (or (macro-function symbol) (and (fboundp symbol) (symbol-function symbol))))
         (source (when fun (ignore-errors (si:find-definition-source fun))))
         (path (when source (si:definition-source-pathname source)))
         (offset (when source (si:definition-source-character-offset source))))
    (when (and path (probe-file path) (uiop:subpathp (truename path) *source-root*))
      (let* ((text (uiop:read-file-string path)) (pos (min (or offset 0) (length text)))
             (start (or (position-if-not (lambda (ch) (member ch '(#\Space #\Tab #\Return #\Newline)))
                                         text :start pos) pos))
             (line (1+ (count #\Newline text :end start))))
        (object "file" (namestring (uiop:subpathp (truename path) *source-root*))
                "line" line "excerpt" (subseq text start (min (length text) (+ start 1400))))))))

(defun callers (symbol)
  "List known named compiled callers. Compiler inlining can hide call sites."
  (remove-duplicates
   (append (loop for (name . source) in (ignore-errors (si:who-calls symbol))
                 when (symbolp name) collect name)
           (loop for fun in (ignore-errors (si:find-function-callers (symbol-function symbol)))
                 for name = (sb-kernel:%fun-name fun) when (symbolp name) collect name))))

(defun image-changes ()
  "List definitions and recorded operations installed only in this Lisp image."
  (map 'vector #'copy-seq *changes*))

(defun mark-change (name)
  (pushnew name *changes* :test #'equal)
  (setf c::*image-revision* (c::token)))

(defmacro redefine (definition)
  "Install a trusted DEFUN or DEFMETHOD from the developer REPL.
Invalidate pending edits. Reload Studio to refresh its context. To revert,
restart from saved sources and resume the journaled draft."
  (unless (member (car definition) '(defun defmethod)) (error "Expected DEFUN or DEFMETHOD"))
  `(prog1 ,definition (mark-change ,(format nil "~S ~S" (car definition) (second definition)))))

(defparameter *recordable*
  '("scene/set-property" "scene/revert-property" "scene/rename-node"
    "scene/set-phase" "scene/key-joint" "scene/unkey-joint"))

(defun recordable-p (edit)
  "Whether EDIT, one entry of the history, can be part of a recorded action."
  (and (member (field edit "operation") *recordable* :test #'equal) t))
(defun checked-step (step)
  (let ((name (field step "operation")))
    (unless (member name *recordable* :test #'equal)
      (error "Record property, name, phase or joint edits on one target."))
    (let ((op (c:describe-operation name)))
      (unless (equal (field step "schema") (o:content-id op))
        (c::reject "stale-schema" "operation" "A recorded operation changed. Record it again."))
      op)))

(defun record-tool (draft count name &key bindings)
  "Capture the last COUNT compatible authoring changes in chronological order.
BINDINGS contains (zero-based-step input-name parameter-name) triples.
Return a JSON object that INSTALL-TOOL can register in a fresh image."
  (let ((history (c:history draft)))
    (unless (and (typep count '(integer 1 32)) (<= count (length history)))
      (error "Choose 1 to 32 completed edits from History."))
    (let* ((edits (reverse (subseq history 0 count))) (first (aref edits 0))
           (steps
             (map 'vector
                  (lambda (edit)
                    (checked-step edit)
                    (unless (and (equal (field first "node") (field edit "node"))
                                 (equal (field first "scene") (field edit "scene")))
                      (error "All recorded edits must target the same node."))
                    (object "operation" (field edit "operation") "schema" (field edit "schema")
                            "inputs" (field edit "inputs") "parameters" (object)))
                  edits)))
      (loop for (i key parameter) in bindings for step = (aref steps i) do
        (unless (nth-value 1 (field (field step "inputs") key))
          (error "No ~A input at step ~D" key i))
        (setf (gethash key (field step "parameters")) parameter))
      (object "name" name "format" 1 "steps" steps))))

(defun replay (steps doc scene node args)
  (let ((scratch (c:open-draft doc)))
    (loop for step across steps for inputs = (c::copy-data (field step "inputs")) do
      (checked-step step)
      (maphash (lambda (key param) (setf (gethash key inputs) (field args param)))
               (field step "parameters"))
      (c:commit scratch (c:make-request scratch (field step "operation") scene node inputs)))
    (values (c:project scratch)
            (object "steps" (reverse (c:history scratch)) "resultScene" scene "resultNode" node))))

(defun install-tool (recording)
  "Register a data-only recording under recorded/NAME. Preview and commit
validate every step. Replay publishes one undoable document replacement."
  (let* ((record (c::copy-data recording)) (name (field record "name"))
         (steps (field record "steps")) (sample (object)) (ports nil))
    (unless (and (eql 1 (field record "format")) (stringp name) (<= 1 (length name) 48)
                 (every (lambda (ch) (or (alphanumericp ch) (find ch "_-"))) name)
                 (vectorp steps) (<= 1 (length steps) 32))
      (error "Use a short tool name containing letters, numbers, hyphens or underscores."))
    (loop for step across steps for spec = (checked-step step) do
      (maphash
       (lambda (key param)
         (let ((port (find key (field spec "inputs") :key (lambda (x) (field x "name")) :test #'equal)))
           (unless (and port (stringp param) (plusp (length param))) (error "Invalid parameter"))
           (push (list param (find-symbol (string-upcase (field port "type")) :keyword)) ports)
           (setf (gethash param sample) (field (field step "inputs") key))))
       (field step "parameters")))
    (let ((id (concatenate 'string "recorded/" name)))
      (c:register-operation id (reverse ports) (format nil "Replay ~D edits on the selected node." (length steps))
        (lambda (doc scene node args) (replay steps doc scene node args))
        :effect "recording" :sample sample)
      (pushnew id *changes* :test #'equal)
      id)))
