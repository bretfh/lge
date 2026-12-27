(defpackage #:lisp-graphics/scene/document
  (:use #:cl)
  (:local-nicknames (#:json #:com.inuoe.jzon))
  (:export #:load-project #:parse-project #:validate #:instantiate #:register-kind
           #:catalogue #:kind-help #:object #:field #:find-scene #:world #:world-actors
           #:actor #:actor-path #:actor-kind #:actor-properties #:actor-state
           #:actor-target #:property #:locate #:world-clock #:world-placements #:actor-parent #:actor-asset
           #:kind-receive #:kind-of #:kind-step #:kind-draw #:kind-place #:*kinds* #:*find-kind*))
(in-package #:lisp-graphics/scene/document)

(defun object (&rest fields)
  "Build a string-keyed JSON object from alternating names and values.
For example, (object \"width\" 3 \"solid\" 1) builds a Box property map."
  (let ((table (make-hash-table :test #'equal)))
    (loop for (key value) on fields by #'cddr do (setf (gethash key table) value))
    table))

(defun field (table name &optional fallback)
  "Look up NAME in a project or provider object. Return the value and a
presence flag. FALLBACK applies only when the field is absent."
  (gethash name table fallback))

(defstruct kind spatial fields draw step receive place limit documentation field-help field-units)
(setf (documentation 'kind-draw 'function) "Return the callback that builds this kind's boxes from one actor."
      (documentation 'kind-step 'function) "Return the per-step callback accepting an actor and elapsed seconds."
      (documentation 'kind-place 'function) "Return the callback that says where an actor of this kind stands under its parent, or NIL."
      (documentation 'kind-receive 'function) "Return the receiver for an event targeting an actor of this kind.")
(defvar *kinds* (object) "Kind names mapped to registered schemas. Extend this table via REGISTER-KIND.")
(defparameter *transform* '(("x" 0 -1000 1000) ("y" 0 -1000 1000)
                            ("z" 0 -1000 1000) ("yaw" 0 -360 360)))

(defun register-kind (name fields &key (spatial t) draw step receive place limit documentation field-help field-units)
  "Register or replace a node kind before loading a project. NAME is a
case-sensitive string. FIELDS is a list of (name default minimum maximum)
or (name hex-colour) rows. A row (name default nil nil format) with the
format image, sound or text holds a resource's name or plain text. Spatial kinds inherit x, y, z and yaw. Use :SPATIAL NIL for logical nodes.

DRAW takes an actor and returns a list of BLOCK-SHAPE vectors. STEP takes
the actor and elapsed seconds. RECEIVE takes an event's target actor.
PLACE takes the actor and returns its X, Y, Z and yaw in radians under its
parent, for a kind that does not stand where its properties say.
LIMIT caps instances per expanded scene. Supply DOCUMENTATION for the
guide, FIELD-HELP pairs of (field-name . tip) and FIELD-UNITS pairs of
(field-name . unit) for the Inspector and authoring operations.
Register trusted callbacks in both Studio and standalone play images."
  (let ((all (append (when spatial *transform*) fields)))
    (assert (and (plusp (length name)) (not (equal name "Instance"))
                 (= (length all) (length (remove-duplicates all :key #'first :test #'equal)))))
    (unless (and (or (null documentation) (stringp documentation))
                 (every (lambda (pair)
                          (and (consp pair) (assoc (car pair) all :test #'equal) (stringp (cdr pair))))
                        (append field-help field-units)))
      (error "Invalid help for node kind ~A" name))
    (setf (gethash name *kinds*)
          (make-kind :spatial spatial :fields all :draw draw :step step :receive receive :place place :limit limit
                     :documentation documentation :field-help field-help :field-units field-units))))

(defun catalogue ()
  "Return a fresh table mapping registered kind names to field vectors.
Each row starts with the property name and default, followed by any bounds
and format tag. Treat nested defaults as read-only."
  (let ((out (object)))
    (maphash (lambda (name kind)
               (setf (gethash name out)
                     (map 'vector (lambda (row) (coerce row 'vector)) (kind-fields kind))))
             *kinds*)
    out))

(defun required (table key)
  (let ((v (field table key)))
    (unless (and (stringp v) (<= 1 (length v) 100)
                 (some (lambda (ch) (and (graphic-char-p ch) (char/= ch #\Space))) v))
      (error "Expected a short string for ~A" key))
    v))

(defun identifier (table)
  (let ((id (required table "id")))
    (unless (every (lambda (c) (or (alphanumericp c) (find c "_-"))) id)
      (error "Invalid ID ~S" id))
    id))

(defun items (table key &optional (limit 1024))
  (let ((v (field table key)))
    (unless (and (vectorp v) (not (stringp v)) (<= 1 (length v) limit))
      (error "~A requires 1 to ~D records" key limit))
    v))

(defun find-scene (project id)
  "Return the scene record with ID in PROJECT. Signal an error if missing.
Use the stable ID stored in the project even after renaming the scene."
  (or (find id (items project "scenes" 128) :key #'identifier :test #'equal)
      (error "Missing scene ~S" id)))

(defvar *load-figure* nil)
(defvar *valid-performance* nil)
(defvar *find-kind* (constantly nil) "Called with a type nobody registered, to register it.")
(defun kind-of (type)
  "Resolve a registered type name to its schema and callbacks, or signal an error."
  (or (gethash type *kinds*) (progn (funcall *find-kind* type) (gethash type *kinds*)) (error "Unregistered node type ~S" type)))

(defun kind-help (name &optional field)
  "Return the registered description for kind NAME or one FIELD.
An undocumented field returns NIL. Unknown kinds signal an error."
  (let ((kind (kind-of name)))
    (if field (cdr (assoc field (kind-field-help kind) :test #'equal))
        (kind-documentation kind))))

(defun valid-keys (rows clip-count joint-count)
  (let ((seen (make-hash-table :test #'equalp)))
    (and (vectorp rows) (not (stringp rows)) (<= (length rows) 4096)
         (loop for row across rows always
           (and (vectorp row) (= 6 (length row))
                (integerp (aref row 0)) (<= 0 (aref row 0) (1- clip-count))
                (integerp (aref row 1)) (<= 0 (aref row 1) (1- joint-count))
                (<= 0 (aref row 2) 1)
                (loop for i from 3 below 6 always (<= -180 (aref row i) 180))
                (let ((key (subseq row 0 3)))
                  (unless (gethash key seen) (setf (gethash key seen) t))))))))

(defun valid-terrain (rows)
  (and (vectorp rows) (not (stringp rows)) (member (length rows) '(0 81))
       (loop for row across rows always
          (and (vectorp row) (not (stringp row)) (= 2 (length row))
               (typep (aref row 0) '(integer 0 40))
               (let ((color (aref row 1)))
                 (or (equal color "")
                     (and (stringp color) (= 7 (length color)) (char= #\# (char color 0))
                          (every (lambda (c) (digit-char-p c 16)) (subseq color 1)))))))))

(defun properties (type node &optional override)
  (let ((spec (kind-fields (kind-of type))) (props (object)))
    (loop for (name default) in spec do (setf (gethash name props) default))
    (dolist (source (remove nil (list node override)))
      (maphash
       (lambda (key value)
         (destructuring-bind (name default &optional min max format)
             (or (assoc key spec :test #'equal) (error "~A has no property ~A" type key))
           (unless (cond ((equal format "joint-keys") (valid-keys value min max))
                         ((equal format "performance") (and *valid-performance* (funcall *valid-performance* type value)))
                         ((equal format "terrain") (valid-terrain value))
                         ((member format '("image" "sound" "text") :test #'equal) (and (stringp value) (<= (length value) 128)))
                         ((numberp default)
                          (and (realp value) (<= min value max)
                               (or (not (equal format "integer")) (integerp value))))
                         (t (and (stringp value) (= 7 (length value)) (char= #\# (char value 0))
                                 (every (lambda (c) (digit-char-p c 16)) (subseq value 1)))))
             (error "Invalid ~A.~A value ~S" type name value))
           (setf (gethash name props) value)))
       (field source "props" (object))))
    props))

(defstruct actor
  "One expanded node. Its runtime properties and state belong to a single WORLD."
  path kind parent properties target asset (state (object)))
(setf (documentation 'actor-path 'function) "Return the slash-separated instance path accepted by LOCATE."
      (documentation 'actor-kind 'function) "Return the registered kind name after expanding any scene reference."
      (documentation 'actor-parent 'function) "Return the transform parent, or NIL for the world root."
      (documentation 'actor-properties 'function) "Return the live property table with defaults and overrides applied. Treat nested key arrays as shared."
      (documentation 'actor-state 'function) "Return this actor's transient state table. A new world starts with an empty table."
      (documentation 'actor-target 'function) "Return the receiving actor for SIGNAL-TARGET, or NIL if disconnected."
      (documentation 'actor-asset 'function) "Return the shared baked asset record for a Mesh actor, otherwise NIL. Treat it as read-only.")

(defun checked-mesh (node)
  "Check baked data before it reaches the renderer, without invoking an authoring tool."
  (let* ((asset (field node "asset")) (artifact (field asset "artifact"))
         (positions (items artifact "positions" 24576)) (indices (items artifact "indices" 24576))
         (boxes (field artifact "colliders" #())) (colours (field artifact "colours")) (recipe (field asset "recipe")))
    (required recipe "operation")
    (required asset "implementation")
    (required asset "revision")
    (required asset "artifactHash")
    (unless (and (equal (field asset "output") "triangle-mesh/1")
                 (equal (field asset "frame") "Y-up")
                 (typep (field recipe "version") '(integer 1 *))
                 (hash-table-p (field recipe "parameters"))
                 (>= (length positions) 9) (zerop (mod (length positions) 3))
                 (plusp (length indices)) (zerop (mod (length indices) 3))
                 (every (lambda (x) (and (realp x) (< (abs x) 100000))) positions)
                 (every (lambda (x) (and (integerp x) (<= 0 x) (< (* 3 x) (length positions)))) indices)
                 (or (null colours)
                     (and (vectorp colours) (not (stringp colours)) (= (* 3 (length colours)) (length indices))
                          (every (lambda (v) (and (stringp v) (or (equal v "") (and (= 7 (length v)) (char= #\# (char v 0)) (every (lambda (c) (digit-char-p c 16)) (subseq v 1)))))) colours)))
                 (vectorp boxes) (not (stringp boxes)) (<= (length boxes) 128)
                 (every (lambda (v)
                          (and (vectorp v) (= 6 (length v))
                               (every (lambda (x) (and (realp x) (< (abs x) 100000))) v)
                               (every #'plusp (subseq v 3)))) boxes))
      (error "Invalid baked mesh for ~A" (identifier node)))
    asset))
(defstruct world
  "An expanded scene with its own simulation clock, actor list and path index."
  actors index (clock 0.0) placements)
(setf (documentation 'world-actors 'function) "Return the world-owned list of actors in expansion order, with parents before children."
      (documentation 'world-clock 'function) "Return simulated seconds since instantiation. ADVANCE updates this clock.")
(setf (documentation 'world-placements 'function) "Where every actor stood when the consumers were last told.")
(defun property (actor name)
  "Return ACTOR's effective property named NAME, including inherited
values and instance overrides. Runtime changes last for this world only."
  (field (actor-properties actor) name))
(defun locate (world path)
  "Find an actor by its expanded path, or return NIL. In Courtyard,
(locate world \"west/crest\") finds the crest inside the west gate instance.
Paths use node IDs. Ordinary parent nodes do not add a path component."
  (field (world-index world) path))

(defun instantiate (project &optional (scene-id (field project "entry")))
  "Expand SCENE-ID or the entry scene into a new WORLD.
Each instance replaces its source root, inherits properties and owns fresh
runtime state. Instance paths include the IDs of enclosing instances.
Try this from the LGE checkout to build a world without a renderer.
(lisp-graphics/scene:instantiate (lisp-graphics/scene:load-project \"examples/courtyard/project.json\"))"
  (let ((index (object)) (actors nil) (total 0) (indices 0) (counts (object)))
    (labels ((expand-scene (id prefix parent stack override)
               (when (member id stack :test #'equal) (error "Cyclic scene reference to ~A" id))
               (when (> (length stack) 48) (error "Scene nesting is too deep"))
               (let ((scope (object)) (targets nil) (root nil))
                 (loop for node across (items (find-scene project id) "nodes")
                       for key = (identifier node)
                       for type = (required node "type")
                       for pid = (field node "parent")
                       for up = (if root (or (field scope pid)
                                             (error "Parent ~S must precede ~A" pid key))
                                   parent)
                       for path = (if (and override (not root)) prefix
                                      (if (zerop (length prefix)) key
                                          (concatenate 'string prefix "/" key)))
                       for instance = (equal type "Instance")
                       for applied = (and (not root) override)
                       do (required node "name")
                          (when (field node "rig")
                            (unless *load-figure* (error "This player cannot load embedded figures"))
                            (funcall *load-figure* type (field node "rig")))
                          (unless (hash-table-p (field node "props"))
                            (error "Node ~A requires a property object" key))
                          (when (and (not instance) (field node "source"))
                            (error "Only instances may reference a source scene"))
                          (when (or (> (incf total) 4096) (> (length path) 1024))
                            (error "Scene expansion limit exceeded"))
                          (when (or (field scope key)
                                    (and (not root) (or pid instance)))
                            (error "Duplicate ID or invalid root ~A" key))
                          (let* ((a (if instance
                                        (expand-scene (required node "source") path up
                                                      (cons id stack) node)
                                        (make-actor :kind type :path path :parent up
                                                    :properties (properties type node applied))))
                                 (target (field node "target")))
                            (unless instance
                              (when (equal type "Mesh")
                                (let ((asset (checked-mesh node)))
                                  (incf indices (length (field (field asset "artifact") "indices")))
                                  (when (> indices 98304) (error "Scene exceeds 32768 procedural triangles"))
                                  (setf (actor-asset a) asset)))
                              (let ((limit (kind-limit (kind-of type))))
                                (when (and limit (> (incf (gethash type counts 0)) limit))
                                  (error "A scene supports up to ~D instances of ~A" limit type)))
                              (setf (gethash path index) a)
                              (push a actors))
                            (when target (push (cons a target) targets))
                            (setf (gethash key scope) a)
                            (unless root (setf root a))))
                 (loop for (from . key) in targets for to = (field scope key) do
                   (unless (and to (kind-receive (kind-of (actor-kind to))))
                     (error "Missing or incompatible event receiver ~S in ~A" key id))
                   (setf (actor-target from) to))
                 root)))
      (expand-scene scene-id "" nil nil nil)
      (make-world :actors (nreverse actors) :index index))))

(defun validate (project)
  "Check the format, entry scene and every expanded scene in PROJECT.
Return the same project on success. Signal an error for invalid references,
cycles, unregistered kinds, bad property values or expansion limits."
  (unless (eql 1 (field project "version")) (error "Unsupported scene format"))
  (required project "name")
  (find-scene project (required project "entry"))
  (let ((seen (object)))
    (loop for scene across (items project "scenes" 128) for id = (identifier scene) do
      (required scene "name")
      (when (field seen id) (error "Duplicate scene ~A" id))
      (setf (gethash id seen) t)
      (instantiate project id)))
  project)

(defun parse-project (text)
  "Decode a JSON string and validate every scene. Register custom kinds
and any required GLB revision before parsing. No Lisp forms are evaluated."
  (validate (json:parse text)))
(defun load-project (path)
  "Read the JSON project at PATH and return a validated document.
Call INSTANTIATE to create a playable world. Loading does not start a server."
  (parse-project (uiop:read-file-string path)))
