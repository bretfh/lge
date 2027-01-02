(defpackage #:lisp-graphics/help
  (:use #:cl)
  (:documentation "Find a supported call by name without loading its host.
Use LOOKUP for one structured result, or TASKS to choose an entry point.")
  (:export #:stable-calls #:lookup #:tasks #:make-catalog #:add-task))
(in-package #:lisp-graphics/help)

(defparameter *stable-calls*
  '("app:bind-action" "app:drive" "app:key-code" "app:key-name" "app:post"
    "app:render-view" "app:run" "app:stop" "audio:emit" "audio:play"
    "builder:controls" "camera/rig:make-rig" "draft:commit" "draft:preview"
    "draft:propose-property-change" "editor:execute" "game:load-game"
    "game:save-game" "game:setup" "game:tick" "help:add-task" "help:lookup"
    "help:make-catalog" "help:stable-calls" "help:tasks" "render:draw"
    "render:layout" "render:sprites" "render:use-image" "scene:load-project"
    "scene:route" "sprite:make-tile-map" "sprite:map-path" "studio:export"
    "studio:load-project" "studio:new-project" "studio:open-project"
    "studio:register-panel" "studio:release" "studio:unregister" "studio/replay:seek"
    "ui:button" "ui:handle-action" "ui:label" "ui:list-view" "ui:picture"
    "ui:text-field" "ui:view" "window:run" "world:advance" "world:find-actor"))

(defun stable-calls ()
  "Return a fresh list of the short public names covered by the compatibility tests.
Use LOOKUP for the owning system, signature and documentation of each call."
  (mapcar #'copy-seq *stable-calls*))

(defparameter *tasks*
  '(("Respond to a click" "ui:button" "ui:handle-action"
     "(ui:button \"Add\" :id \"add\" :on-activate :increment :value 2)"
     "Activation delivers :increment with value 2 to the owner.")
    ("Edit text" "ui:text-field" "ui:event-subject"
     "(ui:text-field \"1\" :id \"speed\" :on-commit :edit :subject \"speed\")"
     "Enter commits text. Escape cancels the edit.")
    ("Scroll a collection" "ui:list-view" "ui:label"
     "(ui:list-view \"rows\" 1000 28 (lambda (i) (ui:label (princ-to-string i))))"
     "Build only the visible rows. Indexes start at zero.")
    ("Draw flat artwork" "ui:picture" "ui:column"
     "(ui:picture 80 60 '((0 0 80 60 #x223344) (12 18 24 24 #xff9966)))"
     "Rectangles use artboard coordinates and retain their aspect ratio.")
    ("Print numbered lines" "editor:execute" "editor:replace-range"
     "(editor:execute (editor:make-buffer \"Hello\") \"1n\")"
     "Run one line command on a buffer. Only w invokes its writer.")
    ("Read a window's controls" "builder:controls" "builder:set-property"
     "(builder:controls (builder:read-design \"(defmethod ui:view ((self main)) (ui:column (list)))\" \"main\"))"
     "Edits return the file's new text. Forms you did not change stay as they were.")
    ("Choose a backend" "app:run" "app:stop"
     "(app:run #'make-courtyard :backend :browser :port 8391)"
     "Use :sdl for a local window. Keep the returned browser host to stop it.")
    ("Start a local nREPL" "serve/nrepl:start" "serve/nrepl:stop"
     "(lisp-graphics/serve/nrepl:start :port 4011)"
     "Any local process can evaluate Lisp. Connect with lge repl. For CLI on/off control launch with --repl."
     "repl connect live debug session")
    ("Edit a running application" "app:post" "app:with-session"
     "(app:post host (lambda () (core:dispatch (app:root host) :open)))"
     "Run this function during the next turn with the host's resources bound.")
    ("Step an application" "app:drive" "app:tick"
     "(app:drive host :events (list (list :key (app:key-code :space) 0)) :seconds 1/60)"
     "Dispatch input before advancing the simulation on a headless host.")
    ("Give a player a camera" "app:render-view" "app:current-viewer"
     "(defmethod app:render-view ((game arena) host viewer) (draw-camera game host viewer))"
     "Submit the player's camera after shared drawing. Each viewer gets one call per sample.")
    ("Show a private texture" "render:use-image" "render:image"
     "(render:use-image host (player-map viewer))"
     "Build the image once per revision with render:image. Omit it to restore the shared texture.")
    ("Name a key" "app:key-name" "app:key-code"
     "(app:key-name 26)"
     "Returns KeyW for the physical key. Use app:key-code to resolve a saved binding.")
    ("Play a private cue" "audio:play" "app:current-viewer"
     "(audio:play host \"notice\" :viewer (app:current-viewer))"
     "Call during viewer input. Omit :viewer to play a shared cue.")
    ("Move a sound" "audio:emit" "audio:level"
     "(audio:emit host \"motor\" \"idle\" :position #(2 0 0) :gain 0.5)"
     "Call during rendering. Omitting this ID on the next render stops the emitter.")
    ("Submit a mesh" "render:draw" "render:draws"
     "(render:draw host \"gate\" :pass \"objects\" :mesh \"unit\")"
     "Submit during core:render. A new render replaces the node's previous draws.")
    ("Run a component" "window:run" "ui:with-view"
     "(window:run (make-instance 'counter) :title \"Counter\")"
     "Opens a main-thread window until quit.")
    ("Declare a vertex layout" "render:layout" "render:mesh"
     "(render:layout \"triangle\" '(position 3 :f32))"
     "Register a 12-byte vertex layout. Reusing its name replaces it.")
    ("Find a gate" "world:find-actor" "world:state-value"
     "(world:find-actor level \"west\")" "Returns the actor or NIL.")
    ("Advance a simulation" "world:advance" "world:interact"
     "(world:advance level :seconds 1.0)" "Mutates only the running world.")
    ("Change a property" "draft:propose-property-change" "draft:preview"
     "(draft:propose-property-change draft :scene \"main\" :node \"west\" :property \"speed\" :value 2)"
     "Builds a request. Only COMMIT publishes it to the draft.")
    ("Preview an edit" "draft:preview" "draft:commit"
     "(draft:preview draft edit)" "Returns the proposal and candidate without changing history.")
    ("Find a path on a tile map" "sprite:map-path" "sprite:map-collision-p"
     "(sprite:map-path (sprite:make-tile-map :columns 3 :rows 3) 0 0 2 2)"
     "Returns a shortest path through the grid, including both endpoints." "pathfinding navigation 2d tiles")
    ("Find a route around obstacles" "scene:route" "scene:sees-p"
     "(scene:route world '(0 0 2) '(0 0 -2))"
     "Returns waypoints on foot or NIL when no route was found." "pathfinding navigation 3d collision")
    ("Orbit a character" "camera/rig:make-rig" "camera/rig:follow!"
     "(rig:make-rig :want 6.0 :zoom 6.0 :pitch -.4)"
     "Use rig as the local nickname of lisp-graphics/camera/rig." "camera third person chase")
    ("Bind a key to an action" "app:bind-action" "app:action-held-p"
     "(app:bind-action host :jump :key :space)"
     "Bind in core:enter. Handle the action in core:handle-event." "input controls keyboard")
    ("Save progress" "game:save-game" "game:load-game"
     "(game:save-game path \"expedition\" 1 state)"
     "Write a versioned JSON snapshot of your game state." "persistence savegame")
    ("Add a Studio panel" "studio:register-panel" "studio:unregister"
     "(studio:register-panel \"Tools\" #'make-tools :dock :bottom)"
     "Keep the returned panel to unregister it when finished." "plugin extension editor")
    ("Inspect a recorded moment" "studio/replay:seek" "studio/replay:branch"
     "(replay:seek recording 12)"
     "Use replay as the local nickname of lisp-graphics/studio/replay." "debug replay timeline")
    ("Read a jointed model" "model:read-model" "model:decode"
     "(model:read-model #p\"models/lantern.model\")"
     "Read named parts with pivots and corner attributes." "mesh triangles import")
    ("Build an indexed mesh" "geometry:part-mesh" "geometry:submit"
     "(geometry:submit \"cap\" (geometry:part-mesh part \"ink\"))"
     "Declare the ink layout first with render:layout. Submit during setup." "triangles geometry model")
    ("Load project tools" "studio:load-extension" "studio:unload-extension"
     "(studio:load-extension project)"
     "Load the trusted project's NAME/studio companion and install its tools." "plugin panel help extension")
    ("Package a release" "studio:release" "studio:export"
     "(studio:release project #p\"dist-1/\" \"1.0.0\")"
     "Load lisp-graphics/studio first. Build a trusted project and return local archive and checksum paths." "ship export distribute build")
    ("Update a game" "game:tick" "game:setup"
     "(defmethod game:tick ((g arena) seconds) (move-actors g seconds))"
     "Specialize this method on your game. Seconds is elapsed time.")))

(defclass catalog ()
  ((package :initarg :package :reader catalog-package)
   (system :initarg :system :reader catalog-system)
   (rows :initform nil :accessor rows)))

(defun make-catalog (package system)
  "Create a private help catalog for the exports of PACKAGE, loaded by SYSTEM.
Pass it to TASKS and LOOKUP with :CATALOG. The engine catalog stays separate."
  (check-type system string)
  (make-instance 'catalog :package (or (find-package package) (error "No package ~A" package)) :system system))

(defun external-name (catalog symbol)
  (let ((package (catalog-package catalog)))
    (multiple-value-bind (found status) (find-symbol (symbol-name symbol) package)
      (unless (and (eq found symbol) (eq status :external)) (error "~S is not exported by ~A" symbol package)))
    (string-downcase (format nil "~A:~A" (package-name package) (symbol-name symbol)))))

(defun add-task (catalog title symbol &key related example effect topics)
  "Describe an exported SYMBOL in CATALOG. Supply strings for TITLE, EXAMPLE, EFFECT
and searchable TOPICS. RELATED is another export. Repeating SYMBOL updates its entry."
  (check-type title string)
  (dolist (value (list example effect topics)) (check-type value (or null string)))
  (let* ((name (external-name catalog symbol))
         (row (list title name (and related (external-name catalog related)) example effect topics)))
    (setf (rows catalog) (append (remove name (rows catalog) :key #'second :test #'equal) (list row)))
    name))

(defun tasks (&key query catalog)
  "Return (title call) pairs matching all words in QUERY. Omit CATALOG for LGE tasks."
  (loop with words = (when query (uiop:split-string query))
        for row in (if catalog (rows catalog) *tasks*)
        when (every (lambda (word)
                      (some (lambda (text) (and text (search word text :test #'char-equal)))
                            (list (first row) (second row) (sixth row))))
                    words)
          collect (list (copy-seq (first row)) (copy-seq (second row)))))

(defun system-name (prefix)
  (let* ((root "lisp-graphics/")
         (short (if (uiop:string-prefix-p root prefix) (subseq prefix (length root)) prefix)))
    (cond ((member short '("ui" "window" "render" "game" "world" "draft" "studio" "core" "help"
                           "scene" "browser-scene" "app" "audio" "editor" "builder" "canvas" "score" "source"
                           "resource" "film" "sprite" "packaging" "model") :test #'equal)
           (concatenate 'string root short))
          ((member short '("gl/motion" "camera/rig" "geometry") :test #'equal) "lisp-graphics/render")
          ((member short '("studio/git" "studio/check" "studio/moment") :test #'equal) "lisp-graphics/team")
          ((equal short "serve/nrepl") "lisp-graphics/nrepl")
          ((equal short "provider") "lisp-graphics/resource")
          ((equal short "studio/documents") "lisp-graphics/draft")
          ((equal short "studio/handoff") "lisp-graphics/handoff")
          ((equal short "studio/replay") "lisp-graphics/studio-core")
          ((equal short "studio/guide") "lisp-graphics/project"))))

(defun location (symbol)
  (ignore-errors
    (let* ((path (first (first (lisp-graphics/introspection:definition-places symbol '(:function :macro :generic-function)))))
           (root (asdf:system-source-directory :lisp-graphics))
           (file (and path (uiop:subpathp (truename path) (truename root)))))
      (when file
        (let ((relative (namestring file)))
          (when (uiop:string-prefix-p "src/" relative)
            relative))))))

(defun signature (symbol)
  (ignore-errors
    (let ((*package* (symbol-package symbol)) (*print-case* :downcase)
          (*print-pretty* nil) (*print-level* 4) (*print-length* 40))
      (format nil "(~A~{ ~S~})" (string-downcase (symbol-name symbol))
              (lisp-graphics/introspection:lambda-list symbol)))))

(defun lookup (name &key catalog)
  "Resolve a public name such as ui:button to a string-keyed record.
Return status, owning system and available usage details. With CATALOG,
look only in its package. Never evaluate input, intern symbols or load systems."
  (unless (and (stringp name) (<= 1 (length name) 120))
    (error "Supply a qualified name of at most 120 characters"))
  (let* ((result (make-hash-table :test #'equal))
         (text (string-downcase name)) (colon (position #\: text))
         (prefix (and colon (subseq text 0 colon)))
         (system (and prefix (if catalog
                                 (when (string-equal prefix (package-name (catalog-package catalog)))
                                   (catalog-system catalog))
                                 (system-name prefix))))
         (full (when system
                 (if (or catalog (uiop:string-prefix-p "lisp-graphics/" prefix)) prefix
                     (concatenate 'string "lisp-graphics/" prefix))))
         (package (and full (find-package (string-upcase full))))
         (key (and system (subseq text (1+ colon)))))
    (flet ((put (k v) (when v (setf (gethash k result) (copy-seq v)))))
      (when system
        (put "system" system)
        (let* ((qualified (concatenate 'string full ":" key))
               (short (if catalog qualified (subseq qualified (length "lisp-graphics/"))))
               (task (find short (if catalog (rows catalog) *tasks*) :key #'second :test #'equal)))
          (put "name" qualified)
          (put "short" short)
          (put "stability" (cond (catalog "project")
                                 ((member short *stable-calls* :test #'equal) "stable")
                                 (t "experimental")))
          (when task
            (put "task" (first task)) (put "related" (third task))
            (put "example" (fourth task)) (put "effect" (fifth task)))))
      (multiple-value-bind (sym status)
          (when package (find-symbol (string-upcase key) package))
        (cond ((null system) (put "status" "unsupported"))
              ((null package) (put "status" "unloaded"))
              ((not (eq status :external)) (put "status" "unknown"))
              (t
               (let* ((function (fboundp sym))
                      (kind (cond ((macro-function sym) "macro")
                                  ((and function (typep (fdefinition sym) 'generic-function)) "generic")
                                  (function "function") ((find-class sym nil) "type") (t "variable")))
                      (doc (documentation sym (cond (function 'function)
                                                    ((equal kind "type") 'type) (t 'variable)))))
                 (put "kind" kind)
                 (put "status" (if doc "available" "undocumented"))
                 (put "doc" (or doc ""))
                 (put "source" (or (and function (location sym)) "unavailable"))
                 (when function (put "signature" (or (signature sym) "unavailable"))))))))
    result))
