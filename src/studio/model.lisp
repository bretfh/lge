(defpackage #:lisp-graphics/studio/model
  (:use #:cl #:lisp-graphics/scene/document)
  (:local-nicknames (#:json #:com.inuoe.jzon) (#:core #:lisp-graphics/studio/core) (#:shape #:lisp-graphics/studio/shape))
  (:export #:workspace #:writer #:document #:scene-id #:selected #:camera #:review
           #:original #:joint #:elbows #:tool #:snapping #:folded #:tabs #:past #:future
           #:run-id #:face #:frames #:presented #:subject #:paused #:panel #:topic #:messages #:revision #:saved #:gesture
           #:start-work #:open-scene #:select-node #:nodes #:node #:root #:source #:active
           #:identity-of #:figure-info #:figure-infos #:label-of #:kind #:kind-name #:props #:value #:branch #:actor-at
           #:note #:refresh-view #:undo #:redo #:edit #:dirty-p #:num #:edit-world #:install
           #:add-instance #:add-mesh #:initial #:choice #:member-of #:*work* #:*game* #:*path*))
(in-package #:lisp-graphics/studio/model)

(defvar *work* nil "Workspace dynamically bound during one editor request.")
(defvar *game* nil "Scene game serving the active editor request. Its scene lock protects edits.")
(defvar *path* nil "Save destination selected by the launcher, independent of imported project names.")
(defun initial ()
  "Create a fresh orthographic camera vector for the default 3D view."
  (vector 0 0 15 .55 .63))

(defstruct (workspace (:conc-name nil))
  "One editor session. Only its document is written to the project file."
  writer candidate store private-name comparison decisions pending-operation replay frames (presented 0) face beside motion visit
  scene-id selected (camera (initial)) (review (vector -1 -1 0))
  original (joint 0) (elbows (make-hash-table)) (tool "move") snapping folded tabs
  run-id subject paused panel messages revision saved gesture (topic "here"))
(defun document (workspace)
  (or (candidate workspace) (core::draft-document (writer workspace))))
(defun past (workspace) (core::draft-past (writer workspace)))
(defun future (workspace) (core::draft-future (writer workspace)))

(setf (documentation 'writer 'function) "The workspace's draft writer. Browser and game state remain separate."
      (documentation 'document 'function) "The editable JSON-compatible project. Change it with a registered operation."
      (documentation 'scene-id 'function) "Stable ID of the open scene being edited."
      (documentation 'selected 'function) "ID of the selected node in the active scene."
      (documentation 'camera 'function) "Editor view stored separately from the camera used for play."
      (documentation 'review 'function) "Per-session part, joint weight and isolation selections for the rig inspector."
      (documentation 'original 'function) "True when the viewport is comparing uncorrected source animation."
      (documentation 'joint 'function) "Zero-based joint index selected for pose correction."
      (documentation 'elbows 'function) "Map selected wrist indices to explicitly chosen elbow indices for this rig."
      (documentation 'tool 'function) "Current viewport action, one of select, move, rotate or pose."
      (documentation 'snapping 'function) "Snap to nearby faces with a quarter-unit grid fallback and fifteen-degree yaw increments."
      (documentation 'folded 'function) "Node IDs with collapsed branches in the Scene dock."
      (documentation 'tabs 'function) "Open scene IDs with their saved selections and cameras."
      (documentation 'past 'function) "Changes that lead back, newest first. The most recent hundred are kept."
      (documentation 'future 'function) "Undone changes available for redo until the next committed edit."
      (documentation 'run-id 'function) "ID of the scene being played, or NIL in edit mode."
      (documentation 'frames 'function) "The last frames the viewport showed, newest first."
      (documentation 'face 'function) "The face of the selected mesh that edits go to, as an anchor, or NIL."
      (documentation 'presented 'function) "The number of the newest frame."
      (documentation 'subject 'function) "Path selected in the running world for live inspection."
      (documentation 'paused 'function) "True while preview simulation waits for a step or resume command."
      (documentation 'panel 'function) "Active bottom panel name, or NIL when the panel is collapsed."
      (documentation 'messages 'function) "Most recent editor output lines in reverse chronological order."
      (documentation 'revision 'function) "Disk digest expected by the next save, or the string new for a missing file."
      (documentation 'saved 'function) "Content ID at the last successful load or save. NIL denotes an unsaved example."
      (documentation 'gesture 'function) "In-progress viewport interaction. Release commits the result and Escape discards the preview."
      (documentation 'topic 'function) "Selected Help topic. The here topic follows the current selection and play state.")

(defun identity-of (obj)
  "Return the stable ID used by selection, parenting and scene references."
  (field obj "id"))
(defun label-of (obj)
  "Read the display name of a scene or node. Labels need not be unique."
  (field obj "name"))
(defun props (n)
  "Return the node's authored property table. An instance stores only its local overrides here."
  (field n "props"))
(defun member-of (key list)
  "Return the matching tail of a list using EQUAL, or NIL when absent."
  (member key list :test #'equal))
(defun active ()
  "Return the scene record currently open in the workspace."
  (find-scene (document *work*) (scene-id *work*)))
(defun nodes ()
  "Return the active scene's node vector. Index zero is its root."
  (field (active) "nodes"))
(defun root (id)
  "Look up the root node of the scene with ID in the draft."
  (aref (field (find-scene (document *work*) id) "nodes") 0))
(defun node (&optional (key (selected *work*)))
  "Find a node in the active scene, defaulting to the selection. Signal an error on an unknown ID."
  (or (find key (nodes) :key #'identity-of :test #'equal) (error "Unknown node ~A" key)))
(defun kind (n)
  "Return the effective kind of node N, following its shared scene reference if present."
  (field (if (field n "source") (root (field n "source")) n) "type"))
(defvar *figure-infos* (constantly nil))
(defun figure-infos () "The metadata of every loaded animated model." (funcall *figure-infos*))
(defgeneric preview-world (game))
(defun figure-info (&optional (type (shown-kind)))
  "The metadata of the model TYPE names, by default the one selected or being played."
  (find type (figure-infos) :key (lambda (info) (field info "kind")) :test #'equal))
(defun shown-kind ()
  (let ((actor (and *game* (run-id *work*) (actor-at (subject *work*))))) (if actor (actor-kind actor) (kind (node)))))
(defun kind-name (type)
  "Turn a kind ID into the user-facing name, including the registered GLB filename."
  (let ((info (figure-info type))) (if info (field info "name") type)))
(defun actor-at (&optional (key (selected *work*)))
  "Find the live actor at KEY, defaulting to the selected node. Preview actors change during a drag."
  (locate (preview-world *game*) key))
(defun value (n key)
  "Read a resolved live property, including a shared scene's inherited values."
  (if *game* (property (actor-at (identity-of n)) key)
      (field (core::resolved (document *work*) (scene-id *work*) (identity-of n) key) "value")))
(defun dirty-p ()
  "Return true when the current document differs from its last saved form."
  (and (not (and (store *work*) (private-name *work*)))
       (not (equal (saved *work*) (core:head (writer *work*))))))
(defun note (text)
  "Prepend TEXT to the output panel and keep at most one hundred messages."
  (push text (messages *work*))
  (when (> (length (messages *work*)) 100) (setf (cdr (nthcdr 99 (messages *work*))) nil)))
(defun num (v)
  "Parse a bounded numeric input from the browser. Reject expressions and nonnumeric JSON."
  (let ((x (if (stringp v) (json:parse v) v)))
    (unless (and (realp x) (< (abs x) 1000000)) (error "Expected a number"))
    x))

(defun edit-world ()
  "Validate the entire draft and instantiate the active scene for editing."
  (instantiate (validate (document *work*)) (scene-id *work*)))

(defgeneric show-world (game world play))
(defun install (world &optional play)
  "Display WORLD in the editor host when a preview is connected."
  (when *game* (show-world *game* world play)))

(defun select-node (key)
  "Select KEY and unfold its ancestors so the tree can reveal it."
  (setf (selected *work*) (identity-of (node key)) (face *work*) nil)
  (loop for parent = (field (node key) "parent") then (field (node parent) "parent")
        while parent do (setf (folded *work*) (remove parent (folded *work*) :test #'equal))))

(defun open-scene (id)
  "Switch the workspace to scene ID and restore its selection and camera.
Call INSTALL with EDIT-WORLD to refresh the viewport after switching."
  (let* ((w *work*) (old (assoc (scene-id w) (tabs w) :test #'equal))
         (tab (assoc id (tabs w) :test #'equal)) (root (root id)))
    (when old (setf (cdr old) (list (selected w) (camera w))))
    (unless tab (setf (tabs w) (append (tabs w) (list (list id)))))
    (setf (scene-id w) id (camera w) (or (third tab) (initial)))
    (select-node (if (find (second tab) (nodes) :key #'identity-of :test #'equal)
                     (second tab) (identity-of root)))))

(defun replace-project (doc)
  (setf (candidate *work*) (validate doc) (tabs *work*) nil (folded *work*) nil)
  (open-scene (field doc "entry")))

(defun start-work (doc revision)
  "Open PROJECT at its entry scene. REVISION is its disk digest or the
string new for an example that has never been saved."
  (let ((*work* (make-workspace :writer (core:open-draft doc) :revision revision)))
    (open-scene (field doc "entry"))
    (unless (equal revision "new") (setf (saved *work*) (core:head (writer *work*))))
    (note (if (saved *work*) (format nil "Loaded ~A" (label-of doc))
              "Example loaded. Save to create a project."))
    *work*))

(defun refresh-view ()
  "Recover a valid view after history changes without rewinding the user's camera."
  (let* ((w *work*) (doc (document w)) (scenes (field doc "scenes")))
    (flet ((exists (id) (find id scenes :key #'identity-of :test #'equal)))
      (setf (tabs w) (remove-if-not (lambda (tab) (exists (first tab))) (tabs w)))
      (unless (exists (scene-id w)) (open-scene (field doc "entry")))
      (unless (find (selected w) (nodes) :key #'identity-of :test #'equal)
        (select-node (identity-of (aref (nodes) 0))))
      (install (edit-world)))))

(defun undo (&optional context)
  "Undo an authored change, keeping the current selection whenever it still exists."
  (let ((change (core:undo (writer *work*) context)))
    (when change (refresh-view) (note (format nil "Undo ~A" (field change "label"))))))

(defun redo (&optional context)
  "Reapply a recorded change, leaving private camera navigation alone."
  (let ((change (core:redo (writer *work*) context)))
    (when change (refresh-view) (note (format nil "Redo ~A" (field change "label"))))))

(defvar *id-sequence* 0)

(defun fresh-id ()
  (loop for id = (if core::*request-id*
                     (concatenate 'string "n" (core::fingerprint
                       (format nil "~A/~D" core::*request-id* (incf *id-sequence*))))
                     (format nil "n~36R" (random (ash 1 100))))
        unless (or (find id (field (document *work*) "scenes") :key #'identity-of :test #'equal)
                   (find id (nodes) :key #'identity-of :test #'equal)) return id))

(defun make-node (type name)
  (object "id" (fresh-id) "type" type "name" name "props" (object)))

(defun append-nodes (v)
  (setf (gethash "nodes" (active)) (concatenate 'vector (nodes) v)))

(defun add-child (n parent)
  (setf (gethash "parent" n) parent)
  (append-nodes (list n))
  (select-node (identity-of n)))

(defun add-instance (id parent &optional (props (object)) name)
  "Insert a reference to scene ID under PARENT with optional local overrides.
Call inside COMMIT so that invalid references and cycles roll back."
  (let* ((source (find-scene (document *work*) id))
         (n (make-node "Instance" (or name (label-of source)))))
    (setf (gethash "source" n) id (gethash "props" n) props)
    (add-child n parent)))

(defun add-mesh (label asset)
  "Create a reusable mesh scene and a reference in the active scene as one edit."
  (let* ((mesh (make-node "Mesh" label)) (id (fresh-id))
         (scene (object "id" id "name" label "nodes" (vector mesh))))
    (let ((material (field asset "material")))
      (when (and (hash-table-p material) (field material "color"))
        (setf (gethash "colour" (props mesh)) (field material "color"))))
    (setf (gethash "asset" mesh) asset
          (gethash "scenes" (document *work*))
          (concatenate 'vector (field (document *work*) "scenes") (list scene)))
    (add-instance id (identity-of (aref (nodes) 0)))))

(defun branch (key)
  "List the node with KEY and all its descendants in document order."
  (let ((ids (list key)))
    (loop for n across (nodes) when (or (equal key (identity-of n))
                                        (member-of (field n "parent") ids))
          do (push (identity-of n) ids) and collect n)))

(defun reparent (key parent)
  (let ((moved (branch key)))
    (unless (and (field (node key) "parent") (not (member (node parent) moved)))
      (error "Cannot move the root or parent a node to its descendant"))
    (setf (gethash "parent" (node key)) parent
          (gethash "nodes" (active)) (concatenate 'vector (remove-if (lambda (n) (member n moved)) (nodes)) moved))
    (select-node key)))

(defun copy-branch ()
  (unless (field (node) "parent") (error "The root cannot be duplicated"))
  (let* ((old (branch (selected *work*))) (x (value (node) "x"))
         (copies (json:parse (json:stringify (coerce old 'vector))))
         (ids (loop for n in old collect (cons (identity-of n) (fresh-id))))
         (root (aref copies 0)))
    (loop for n across copies do
      (dolist (key '("id" "parent" "target"))
        (let ((pair (assoc (field n key) ids :test #'equal)))
          (when pair (setf (gethash key n) (cdr pair))))))
    (setf (gethash "name" root) (concatenate 'string (label-of root) " copy"))
    (when x (setf (gethash "x" (props root)) (+ x 1)))
    (append-nodes copies)
    (select-node (identity-of root))))

(defun arrange-branch (mode count gap reference)
  (let* ((origin (selected *work*)) (n (node))
         (x (value n "x")) (z (value n "z")))
    (unless (and x z (field n "parent")) (error "Choose a placed scene object."))
    (cond ((member-of mode '("x" "z" "y"))
           (let ((other (node reference)))
             (unless (and (not (eq other n)) (equal (field n "parent") (field other "parent"))
                          (value other mode))
               (error "Choose another placement under the same parent."))
             (setf (gethash mode (props n)) (value other mode))))
          (t
           (unless (and (member-of mode '("row" "column" "scatter"))
                        (typep count '(integer 1 64)) (<= .01 gap 1000))
             (error "Choose 1 to 64 copies and positive spacing up to 1000."))
           (loop for i from 1 to count
                 for radius = (* gap (sqrt (float i 1d0)))
                 for angle = (* i 2.399963229728653d0)
                 for dx = (cond ((equal mode "row") (* i gap)) ((equal mode "scatter") (* radius (cos angle))) (t 0))
                 for dz = (cond ((equal mode "column") (* i gap)) ((equal mode "scatter") (* radius (sin angle))) (t 0))
                 do (select-node origin)
                    (copy-branch)
                    (setf (gethash "name" (node)) (format nil "~A ~D" (label-of n) (1+ i))
                          (gethash "x" (props (node))) (+ x dx)
                          (gethash "z" (props (node))) (+ z dz)))))))

(defun share-setting (n key)
  (unless (and (field n "source") (nth-value 1 (gethash key (props n))))
    (error "Choose an overridden setting on an instance."))
  (setf (gethash key (props (root (field n "source")))) (field (props n) key))
  (remhash key (props n)))

(defun delete-branch ()
  (let* ((parent (field (node) "parent"))
         (removed (branch (selected *work*))) (ids (mapcar #'identity-of removed)))
    (unless parent (error "The root cannot be removed"))
    (setf (gethash "nodes" (active)) (remove-if (lambda (n) (member n removed)) (nodes)))
    (loop for n across (nodes) when (member-of (field n "target") ids) do (remhash "target" n))
    (select-node parent)))

(defun choice (keys clip joint phase)
  "Find a correction key at CLIP, JOINT and normalized PHASE within one millionth."
  (find-if (lambda (row) (and (= clip (aref row 0)) (= joint (aref row 1))
                              (< (abs (- phase (aref row 2))) .000001))) keys))

(defun source ()
  "The node whose mesh the selection shows, in the scene it places when it places one."
  (if (field (node) "source") (root (field (node) "source")) (node)))

(defun write-joints (req)
  (let* ((clip (field req "clip")) (phase (num (field req "phase"))) (keys (coerce (value (node) "keys") 'list))
         (rows (map 'list (lambda (row) (map 'vector #'num row)) (field req "rows"))))
    (unless (and rows (every (lambda (row) (and (= 4 (length row)) (integerp (aref row 0)))) rows)) (error "Each row is joint, x, y, z"))
    (dolist (row rows) (setf keys (remove (choice keys clip (aref row 0) phase) keys)))
    (setf (original *work*) nil
          (gethash "keys" (props (node)))
          (concatenate 'vector keys (mapcar (lambda (row) (concatenate 'vector (vector clip (aref row 0) phase) (subseq row 1))) rows)))))

(defun write-key (req)
  (let* ((n (node)) (clip (value n "clip")) (joint (joint *work*)) (phase (value n "phase"))
         (keys (value n "keys")) (remaining (remove (choice keys clip joint phase) keys)))
    (setf (original *work*) nil
          (gethash "keys" (props n))
          (if (equal "key" (field req "op"))
              (concatenate 'vector remaining
                           (list (vector clip joint phase (num (field req "x"))
                                         (num (field req "y")) (num (field req "z")))))
              remaining))))

(defun edit (op request)
  "Apply a document command to the draft inside COMMIT. OP names the action
and REQUEST supplies its JSON fields. Play and navigation use separate commands."
  (let ((n (node)) (k (field request "key")) (v (field request "value"))
        (name (field request "name")) (type (field request "kind")))
    (cond
      ((equal op "import") (replace-project (parse-project v)))
      ((member-of op '("create" "blank"))
       (let ((s (object "id" (fresh-id) "name" name "nodes" (vector (make-node type name)))))
         (if (equal op "blank")
             (replace-project (object "version" 1 "name" name "entry" (identity-of s) "scenes" (vector s)))
             (progn
               (setf (gethash "scenes" (document *work*))
                     (concatenate 'vector (field (document *work*) "scenes") (list s)))
               (open-scene (identity-of s))))))
      ((equal op "rename") (setf (gethash "name" (active)) name))
      ((equal op "entry") (setf (gethash "entry" (document *work*)) (scene-id *work*)))
      ((equal op "child")
       (let ((initial (field request "props" (object))))
         (if (uiop:string-prefix-p "@" type)
             (add-instance (subseq type 1) (identity-of n) initial name)
             (let ((child (make-node type name)))
               (setf (gethash "props" child) initial)
               (add-child child (identity-of n))))))
      ((equal op "figure")
       (let ((info (if type (figure-info type) (first (figure-infos)))))
         (unless info (error "No such animated model"))
         (let ((child (make-node (field info "kind") (field info "name"))))
           (when (field request "rig") (setf (gethash "rig" child) (field request "rig")))
           (add-child child (identity-of (aref (nodes) 0))))))
      ((equal op "bind-figure")
       (cond ((equal "Mesh" (kind n))
              (let ((initial (object)))
                (dolist (key '("x" "y" "z" "yaw" "scale" "colour"))
                  (setf (gethash key initial) (value n key)))
                (remhash "source" n) (remhash "asset" n)
                (setf (gethash "props" n) initial)))
             ((or (field n "source") (not (figure-info (kind n)))) (error "Choose a mesh or a local figure")))
       (setf (gethash "type" n) type (gethash "rig" n) (field request "rig"))
       (select-node (identity-of n)))
      ((equal op "copy") (copy-branch))
      ((equal op "arrange") (arrange-branch k (field request "count") (field request "gap") v))
      ((equal op "share") (share-setting n k))
      ((equal op "remove") (delete-branch))
      ((equal op "parent") (reparent (identity-of n) v))
      ((equal op "drop")
       (if (uiop:string-prefix-p "@" k)
           (add-instance (subseq k 1) v (field request "props" (object)))
           (reparent k v)))
      ((equal op "name") (setf (gethash "name" n) v))
      ((equal op "target") (if (equal v "") (remhash "target" n) (setf (gethash "target" n) v)))
      ((equal op "revert") (remhash k (props n)))
      ((equal op "property")
       (setf (gethash k (props n)) (if (numberp (value n k)) (num v) v)))
      ((equal op "apply-clip")
       (setf (gethash "keys" (props n)) (field request "keys")
             (gethash "performance" (props n)) (field request "performance")))
      ((equal op "jump") (setf (gethash "phase" (props n)) (num k)))
      ((member-of op '("key" "unkey")) (write-key request))
      ((equal op "joints") (write-joints request))
      ((equal op "shift")
       (dolist (key '("x" "y" "z" "yaw"))
         (when (nth-value 1 (gethash key request)) (setf (gethash key (props n)) (num (field request key))))))
      ((equal op "mesh") (add-mesh name (field request "asset")))
      ((equal op "asset") (setf (gethash "asset" (source)) (field request "asset")))
      ((equal op "edit-mesh")
       (setf (gethash "asset" (source)) (shape:edit-mesh (field (source) "asset") (field request "edit") :at (field request "at") :amount (num (field request "amount" 0)) :colour (field request "colour" ""))))
      ((equal op "drop-edit") (setf (gethash "asset" (source)) (shape:drop-edit (field (source) "asset") (field request "index"))))
      (t (error "Unknown edit ~A" op)))))
