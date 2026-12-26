(defpackage #:lisp-graphics/help
  (:use #:cl)
  (:documentation "Find a supported call by name without loading its host.
Use LOOKUP for one structured result, or TASKS to choose an entry point.")
  (:export #:lookup #:tasks))
(in-package #:lisp-graphics/help)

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
    ("Edit a running application" "app:post" "app:with-session"
     "(app:post host (lambda () (core:dispatch (app:root host) :open)))"
     "Run this function during the next turn with the host's resources bound.")
    ("Step an application" "app:drive" "app:tick"
     "(app:drive host :events '((:key :space)) :seconds 1/60)"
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
    ("Update a game" "game:tick" "game:setup"
     "(defmethod game:tick ((g arena) seconds) (move-actors g seconds))"
     "Specialize this method on your game. Seconds is elapsed time.")))

(defun tasks ()
  "Return the available tasks and their first calls as pairs."
  (loop for (title name) in *tasks* collect (list title name)))

(defun system-name (prefix)
  (let* ((root "lisp-graphics/")
         (short (if (uiop:string-prefix-p root prefix) (subseq prefix (length root)) prefix)))
    (when (member short '("ui" "window" "render" "game" "world" "draft" "studio" "core" "help"
                          "scene" "browser-scene" "app" "audio" "editor" "builder" "canvas" "score" "source" "resource" "provider"
                          "studio/documents" "studio/git" "studio/notes" "studio/check" "studio/moment" "studio/handoff")
                  :test #'equal)
      (concatenate 'string root short))))

(defun location (symbol)
  (ignore-errors
    (let* ((source (sb-introspect:find-definition-source (fdefinition symbol)))
           (path (sb-introspect:definition-source-pathname source))
           (root (asdf:system-source-directory :lisp-graphics))
           (file (and path (uiop:subpathp (truename path) (truename root)))))
      (when file
        (let ((relative (namestring file)))
          (when (or (uiop:string-prefix-p "src/" relative)
                    (uiop:string-prefix-p "native/" relative))
            relative))))))

(defun signature (symbol)
  (ignore-errors
    (let ((*package* (symbol-package symbol)) (*print-case* :downcase)
          (*print-pretty* nil) (*print-level* 4) (*print-length* 40))
      (format nil "(~A~{ ~S~})" (string-downcase (symbol-name symbol))
              (sb-introspect:function-lambda-list symbol)))))

(defun lookup (name)
  "Resolve a public name such as ui:button to a string-keyed record.
Return status, owning system and available usage details. Never read NAME
as Lisp, intern a symbol or load a system in response to a query."
  (unless (and (stringp name) (<= 1 (length name) 120))
    (error "Supply a qualified name of at most 120 characters"))
  (let* ((result (make-hash-table :test #'equal))
         (text (string-downcase name)) (colon (position #\: text))
         (system (and colon (system-name (subseq text 0 colon))))
         (package (and system (find-package (string-upcase system))))
         (key (and system (subseq text (1+ colon)))))
    (flet ((put (k v) (setf (gethash k result) v)))
      (when system
        (put "system" system)
        (put "name" (concatenate 'string system ":" key))
        (let* ((short (concatenate 'string (subseq system (length "lisp-graphics/")) ":" key))
               (task (find short *tasks* :key #'second :test #'equal)))
          (put "short" short)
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
