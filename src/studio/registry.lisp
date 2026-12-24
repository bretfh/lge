(defpackage #:lisp-graphics/studio/registry
  (:use #:cl #:lisp-graphics/scene/document)
  (:local-nicknames (#:json #:com.inuoe.jzon))
  (:documentation "Operation signatures and field schemas for the public Studio core."))
(in-package #:lisp-graphics/studio/registry)

(define-condition operation-error (error)
  ((data :initarg :data :reader error-data))
  (:report (lambda (condition stream)
             (write-string (field (error-data condition) "message") stream)))
  (:documentation "A rejected edit. ERROR-DATA carries the field, reason and recovery."))
(setf (documentation 'error-data 'function)
      "Read the structured, JSON-compatible details of an OPERATION-ERROR.")

(defun reject (code key message &key expected actual (recovery "Correct the request and try again."))
  (let ((data (object "code" code "field" key "message" message "recovery" recovery)))
    (when expected (setf (gethash "expected" data) expected))
    (when actual (setf (gethash "actual" data) actual))
    (error 'operation-error :data data)))

(defun copy-data (data)
  (json:parse (json:stringify data)))

(defstruct operation description apply)

(defvar *operations* (object))

(defun example (id fields)
  (let ((out (object)))
    (loop for (key type optional) in fields unless optional do
      (setf (gethash key out)
            (cond ((equal type :property) "speed")
                  ((equal key "kind") "Box")
                  ((equal key "name") "Garden")
                  ((equal id "scene/set-property") 2)
                  ((equal id "scene/place") (if (equal key "key") "@gate" "court"))
                  ((equal id "scene/reparent") "court")
                  ((equal id "scene/set-target") "lamps")
                  ((equal id "scene/import")
                   (json:stringify
                    (object "version" 1 "name" "Garden" "entry" "start" "scenes"
                            (vector (object "id" "start" "name" "Garden" "nodes"
                                            (vector (object "id" "root" "type" "Group"
                                                            "name" "Garden" "props" (object))))))))
                  ((equal type :object) (object))
                  ((equal type :string) "Garden")
                  ((equal id "scene/set-phase") .5d0)
                  (t 0))))
    out))

(defun register-operation (id inputs help function &key (version 1) (effect "scene") replace sample)
  "Register a trusted edit before opening drafts. ID is a namespaced string.
INPUTS lists (name type) pairs, optionally followed by :OPTIONAL. Supported
types are string, number, integer, object, value and property. FUNCTION
receives a detached project, scene ID, node ID and input object. Return
the resulting project and a JSON object describing the change. Do no I/O
or external mutation. Preview can run the function more than once.
SAMPLE supplies example inputs for the reference and palette. Use :REPLACE T
to reload a definition. Increase VERSION if its contract changes."
  (unless (and (stringp id) (position #\/ id) (or replace (not (gethash id *operations*)))
               (typep version '(integer 1 *)) (stringp help) (plusp (length help))
               (stringp effect) (functionp function)
               (= (length inputs) (length (remove-duplicates inputs :key #'first :test #'equal))))
    (error "Invalid or duplicate Studio operation ~S" id))
  (let ((ports
          (loop for (key type optional) in inputs
                do (unless (and (stringp key) (member optional '(nil :optional))
                                (member type '(:string :number :integer :object :value :property)))
                     (error "Invalid input ~S for ~A" key id))
                collect (object "name" key "type" (string-downcase type)
                                "required" (if optional 0 1)))))
    (setf (gethash id *operations*)
          (make-operation :apply function
            :description (copy-data (object "id" id "version" version "help" help
                                            "example" (or sample (example id inputs))
                                            "effect" effect "inputs" (coerce ports 'vector))))))
  id)

(defun lookup (id)
  (or (gethash id *operations*)
      (reject "unknown-operation" "operation" "Unknown operation. Search OPERATIONS." :actual id)))

(defun describe-operation (id)
  "Return a detached description with ID, version, inputs, effect and help."
  (copy-data (operation-description (lookup id))))

(defun operations (&optional (query ""))
  "Find registered edits by name or help text. Return descriptions in ID order."
  (map 'vector #'describe-operation
       (sort (loop for id being the hash-keys of *operations* using (hash-value op)
                   when (or (search query id :test #'char-equal)
                            (search query (field (operation-description op) "help") :test #'char-equal))
                     collect id)
             #'string<)))

(defun property-schema (kind key)
  "Describe KEY on a registered node KIND. Bounds and defaults come from
the same catalogue as scene validation. Includes extension-provided help."
  (let ((row (find key (field (catalogue) kind) :key (lambda (r) (aref r 0)) :test #'equal)))
    (unless row
      (reject "unknown-field" "key" (format nil "~A has no property ~A" kind key) :actual key))
    (destructuring-bind (name default &optional low high format) (coerce row 'list)
      (let* ((type (or format (if (numberp default) "number" "colour")))
             (tip (or (kind-help kind key)
                      (second (assoc key '(("x" "Sideways position relative to the parent.")
                                           ("y" "Height relative to the parent.")
                                           ("z" "Depth relative to the parent.")
                                           ("yaw" "Rotation around the vertical axis in degrees.")
                                           ("solid" "Set Yes to block player movement.")
                                           ("colour" "Pick the colour used to draw this node.")
                                           ("width" "Full size along the local X axis.")
                                           ("height" "Full size along the local Y axis.")
                                           ("depth" "Full size along the local Z axis.")) :test #'equal))
                      (format nil "Set ~A for this ~A." key kind)))
             (unit (or (cdr (assoc key (lisp-graphics/scene/document::kind-field-units
                                        (lisp-graphics/scene/document:kind-of kind)) :test #'equal))
                       (cond ((equal key "yaw") "degrees")
                             ((member key '("x" "y" "z") :test #'equal) "scene units")
                             (t ""))))
             (out (object "name" name "type" type "default" default "help" tip "unit" unit)))
        (when (and low (numberp default))
          (setf (gethash "min" out) low (gethash "max" out) high))
        (copy-data out)))))

(defun target-node (project scene key)
  (let ((owner (find scene (field project "scenes") :key (lambda (s) (field s "id")) :test #'equal)))
    (unless owner (reject "unknown-scene" "scene" "Unknown scene." :actual scene))
    (or (find key (field owner "nodes") :key (lambda (n) (field n "id")) :test #'equal)
        (reject "unknown-node" "node" "Unknown node." :actual key))))

(defun resolved (project scene id key)
  (let* ((node (target-node project scene id))
         (source (field node "source"))
         (root (if source (aref (field (find-scene project source) "nodes") 0) node))
         (kind (field root "type")) (schema (property-schema kind key))
         (local (field (field node "props") key))
         (inherited (and source (field (field root "props") key))))
    (object "scene" scene "node" id "kind" kind "key" key "schema" schema
            "scope" (if source "instance" "node")
            "origin" (cond (local (if source "override" "authored"))
                           (inherited "inherited") (t "default"))
            "value" (or local inherited (field schema "default")))))

(defun number-input (value key)
  (let ((n (if (stringp value) (ignore-errors (json:parse value)) value)))
    (unless (realp n) (reject "invalid-type" key "Expected a number." :actual value))
    n))

(defun normalize-inputs (op input)
  (unless (hash-table-p input) (reject "invalid-type" "inputs" "Expected an input object."))
  (let ((fields (field (operation-description op) "inputs")))
    (loop for key being the hash-keys of input
          unless (find key fields :key (lambda (f) (field f "name")) :test #'equal)
            do (reject "unknown-input" key "Unexpected input." :actual key))
    (loop for port across fields for key = (field port "name") for type = (field port "type")
          do (multiple-value-bind (v present) (gethash key input)
               (cond ((not present)
                      (when (= 1 (field port "required")) (reject "missing-input" key "Required input missing.")))
                     ((equal type "number") (setf (gethash key input) (number-input v key)))
                     ((not (cond ((equal type "integer") (integerp v))
                                 ((equal type "object") (hash-table-p v))
                                 ((member type '("string" "property") :test #'equal) (stringp v))
                                 (t t)))
                      (reject "invalid-type" key (format nil "Expected ~A." type) :actual v)))))
    input))
