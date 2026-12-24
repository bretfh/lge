(defpackage #:lisp-graphics/studio/page
  (:use #:cl #:lisp-graphics/scene #:lisp-graphics/studio/model)
  (:import-from #:spinneret #:with-html-string #:with-html)
  (:export #:page #:button #:options #:modal #:draw #:panels #:number-text #:glyph #:profile-panel))
(in-package #:lisp-graphics/studio/page)


(defun profile-panel (run row)
  "Inspect recorded costs without running a single additional tick."
  (let* ((report (lisp-graphics/studio/replay:profile-summary run))
         (peak (field report "peakUs")) (tick (field row "tick"))
         (bins (field report "bins"))
         (selected (floor (* (1- tick) (length bins)) (field report "count"))))
    (flet ((ms (data key) (/ (field data key) 1000.0)))
      (with-html
        (:h3 "CPU profile")
        (:div :class "cost-strip"
          (loop for bin across bins for i from 0
                for label = (format nil "Tick ~D / ~,2F ms CPU" (field bin "tick") (ms bin "cpuUs")) do
            (:button :type "button" :data-act "seek" :data-key (field bin "tick")
                     :class (when (= i selected) "selected") :aria-label label :title label
                     (:span :style (format nil "height:~D%" (max 3 (round (* 100 (field bin "cpuUs")) (max 1 peak))))))))
        (:p (format nil "p50 ~,2F ~C p95 ~,2F ~C peak ~,2F ms" (ms report "p50Us") (code-char 183) (ms report "p95Us") (code-char 183) (ms report "peakUs")))
        (:div (:b (format nil "Tick ~D   ~,2F ms CPU" tick (ms row "cpuUs")))
              (format nil "   ~,2F ms elapsed" (ms row "micros")))
        (:p (format nil "~,1F KiB allocated ~C ~D steps over time budget"
                    (/ (field row "allocated") 1024.) (code-char 183) (field report "overBudget")))
        (when (plusp (length (field row "spans")))
          (:table :class "cost-table"
            (:thead (:tr (:th "Stage") (:th "Calls") (:th "ms") (:th "Self") (:th "KiB")))
            (:tbody
              (loop for part across (field row "spans") do
                (:tr (:td (field part "name")) (:td (field part "calls"))
                     (:td (format nil "~,2F" (ms part "cpuUs")))
                     (:td (format nil "~,2F" (ms part "selfUs")))
                     (:td (format nil "~,1F" (/ (field part "allocated") 1024.))))))))
        (:p "Select a bar to inspect its busiest tick. Self excludes nested CPU. Allocation includes other threads.")))))

(defun glyph (code)
  "Return a Unicode icon string for the given character code."
  (string (code-char code)))
(defun number-text (v)
  "Encode numbers in JSON notation accepted by HTML number inputs. Leave strings unchanged."
  (if (stringp v) v (com.inuoe.jzon:stringify v)))

(defun page ()
  "Build the static editor shell. A boot request supplies the current draft and dock contents."
  (with-html-string
    (:doctype)
    (:html :lang "en"
      (:head (:meta :charset "utf-8") (:title "LGE Studio")
             (:style (:raw (lisp-graphics/studio/style:styles)))
             (:script :defer t :src "/studio/runtime.js")
             (:script :defer t :src "/studio/editor.js"))
      (:body
        (:header :id "header" "LGE Studio")
        (:main
          (:aside :id "left"
            (:div :class "bar" :id "actions")
            (:div :id "tree" :class "scroll")
            (:div :class "bar" (:b "Files") (:span :class "fill")
                  (:button :id "new" :data-act "new" "+ Scene"))
            (:div :id "files" :class "scroll"))
          (:section
            (:div :id "tabs")
            (:nav :class "bar" :id "tools")
            (:div :id "viewport"
              (:div :id "surface"
                (:iframe :id "game" :title "LGE renderer" :src "/" :tabindex "-1")
                (:div :id "mouse" :tabindex "0" :data-drop "viewport"
                  (:svg :id "axes" :viewbox "0 0 1000 625")))
              (:span :id "mode"))
            (:div :class "bar" :id "hint")
            (:div :class "bar" :id "timeline" :hidden t)
            (:div :id "help-panel")
            (:div :id "log" :class "scroll")
            (:div :class "bar" :id "bottom" (:span :id "notice" "Opening workspace...")))
          (:aside :id "right" (:div :class "bar" (:b "Inspector"))
                  (:div :id "inspector" :class "scroll")))
        (:dialog :id "modal")
        (lisp-graphics/studio/reference-page:dialog)
        (:input :type "file" :accept ".json" :id "import" :hidden t)))))

(defun button (op text &key key active title disabled)
  "Emit a command button with an optional data key and hover description."
  (with-html
    (:button :type "button" :id (unless key op) :data-act op :data-key key
             :disabled (not (null disabled)) :class (when active "active")
             :title (or title (lisp-graphics/studio/guide:action-tip op)) text)))

(defun options (pairs selected)
  "Write select options from value and label pairs, marking SELECTED when present."
  (with-html
    (loop for (value . label) in pairs do
      (:option :value (number-text value) :selected (equalp selected value) label))))

(defun modal (op)
  "Build the project menu or a scene, node or rename form for OP."
  (let* ((menu (equal op "project")) (rename (equal op "rename-scene"))
         (child (equal op "add")) (new (equal op "new"))
         (name (cond (rename (label-of (active))) (child "Box") (new "New scene") (t "New game"))))
    (with-html-string
      (:form :data-submit (cond (rename "rename") (child "child") (new "create") (t "blank"))
        (:h2 (cond (menu "Project") (rename "Rename scene") (new "New scene")
                   (child (format nil "Add child to ~A" (label-of (node)))) (t "New project")))
        (:div :id "content"
          (cond
            (menu
             (:p (if (lisp-graphics/studio/model::store *work*)
                     "Edits are journaled. Save publishes Working. Download exports this draft as a v1 game."
                     (format nil "Save writes the entire workspace to ~A" *path*)))
             (button "new-project" "New project...")
             (button "import" "Import project JSON...")
             (:a :download "project.json" :href "/studio/project.json" "Download project JSON")
             (when (lisp-graphics/studio/model::store *work*)
               (:a :download "published.json" :href "/studio/published.json" "Download published game JSON"))
             (button "entry" "Set current scene as entry")
             (button "rename-scene" "Rename scene..."))
            (t
             (unless rename
               (:label (if child "Type" "Root type")
                 (:select :id "kind" :data-auto (when child "yes")
                   (options (loop for k being the hash-keys in (catalogue) unless (equal k "Mesh")
                                  collect (cons k (kind-name k))) (if child "Box" "Group"))
                   (when child
                     (:optgroup :label "Instances"
                       (loop for s across (field (document *work*) "scenes")
                             unless (equal (identity-of s) (scene-id *work*)) do
                               (:option :value (concatenate 'string "@" (identity-of s)) (label-of s))))))))
             (:label "Name" (:input :id "name" :maxlength 100 :required t :value name)))))
        (:footer (button "cancel-modal" "Cancel")
                 (unless menu (:button :type "submit" :id "confirm"
                                (cond (child "Add") (rename "Rename") (t "Create")))))))))

(defun header ()
  (let ((playing (run-id *work*)))
    (with-html-string
      (:strong (:span (glyph #x25c8)) "LGE " (:span "Studio"))
      (button "project" (format nil "Project ~A" (glyph #x25be)) :disabled playing)
      (button "guide" "Help  F1" :active (equal (panel *work*) "guide"))
      (button "reference" "Lisp API" :key "")
      (button "palette" "Actions" :title "Search operations, inspect or record edits   Ctrl+K" :disabled playing)
      (when (lisp-graphics/studio/takes:take-list) (button "motion" "Motion" :title "Inspect a recorded performance" :disabled playing))
      (when (lisp-graphics/studio/model::store *work*)
        (button "drafts" "Drafts" :title "Switch drafts or review a proposal" :disabled playing))
      (button "save" "Save" :title (if (lisp-graphics/studio/model::store *work*) "Publish Working  Ctrl+S" "Save project  Ctrl+S")
              :disabled (or playing (lisp-graphics/studio/model::private-name *work*)))
      (button "undo" (glyph #x21b6) :title "Undo  Ctrl+Z" :disabled (or playing (null (past *work*))))
      (button "redo" (glyph #x21b7) :title "Redo  Ctrl+Shift+Z" :disabled (or playing (null (future *work*))))
      (:div :class "fill")
      (:div :id "title"
        (when (lisp-graphics/studio/model::store *work*)
          (if (lisp-graphics/studio/model::private-name *work*)
              (format nil "Private / ~A   -   " (lisp-graphics/studio/model::private-name *work*)) "Working   -   "))
        (label-of (document *work*)) (when (dirty-p) " *"))
      (:div :class "fill")
      (button "run" (format nil "~A  Run Project" (glyph #x25b6)) :disabled playing)
      (button "test" (format nil "~A  Scene" (glyph #x25b7)) :disabled playing)
      (button "pause" (if (paused *work*) (glyph #x25b6) "II")
              :disabled (or (not playing) (lisp-graphics/studio/model::motion *work*))
              :title (if (paused *work*) "Resume" "Pause"))
      (button "step" (format nil "~A|" (glyph #x25b8)) :title "Step one frame" :disabled (not (paused *work*)))
      (button "stop" (glyph #x25a0) :disabled (not playing) :title "Stop  F8"))))

(defun tools ()
  (with-html-string
    (loop for (action icon title) in '(("select" #x2196 "Select") ("move" #x2725 "Move")
                                       ("rotate" #x27f3 "Rotate")) do
      (button action (format nil "~A ~A" (glyph icon) title)
              :active (equal action (tool *work*)) :disabled (run-id *work*)))
    (:i)
    (when (lisp-graphics/studio/pose:available-p)
      (button "pose" "Pose" :active (lisp-graphics/studio/pose:active-p)
              :title "Select joints and drag arm handles"))
    (button "snap" "Snap" :title "Quarter units or 15 degrees" :active (snapping *work*) :disabled (run-id *work*))
    (:div :class "fill")
    (dolist (op '("frame" "top" "home"))
      (button op (if (equal op "home") "3D" (string-capitalize op)) :disabled (run-id *work*)))))

(defun actions ()
  (let ((playing (run-id *work*)) (root (not (field (node) "parent"))))
    (with-html-string
      (:b (if playing "Running" "Scene"))
      (:span :class "fill")
      (button "add" "+" :title "Add child" :disabled playing)
      (button "copy" (glyph #x29c9) :title "Duplicate branch  Ctrl+D" :disabled (or playing root))
      (button "remove" (glyph #x2212) :title "Delete branch" :disabled (or playing root)))))

(defun tree-node (n level)
  (let* ((id (identity-of n)) (source (field n "source"))
         (children (remove-if-not (lambda (c) (equal id (field c "parent"))) (nodes)))
         (closed (member-of id (folded *work*)))
         (icon (or (cdr (assoc (field n "type")
                               '(("Player" . #x265f) ("Group" . #x229e) ("Box" . #x2b21)
                                 ("Switch" . #x23fb) ("Counter" . #x25a5) ("Gate" . #x25a3)
                                 ("Instance" . #x25c7)) :test #'equal)) #x25c6)))
    (with-html
      (:button :class (if (equal id (selected *work*)) "row active" "row")
               :data-act "choose" :data-key id :data-drop id
               :draggable (when (plusp level) "true") :data-drag (when (plusp level) id)
               :style (format nil "padding-left:~Dpx" (+ 5 (* level 15)))
        (:span :class "fold" :data-act (when (plusp (length children)) "fold") :data-key id
               (when (plusp (length children)) (glyph (if closed #x25b6 #x25bc))))
        (:span :class (when source "instance") (glyph icon)) (label-of n)
        (when source (:small :data-act "open" :data-key source :title "Open shared scene" (glyph #x2197))))
      (unless closed (loop for child across children do (tree-node child (1+ level)))))))

(defun tree ()
  (with-html-string
    (if (run-id *work*)
        (dolist (actor (world-actors (lisp-graphics/scene/display:live-world *game*)))
          (:button :class (if (equal (actor-path actor) (subject *work*)) "row active" "row")
                   :data-act "subject" :data-key (actor-path actor)
                   (actor-path actor) (:small (kind-name (actor-kind actor)))))
        (tree-node (aref (nodes) 0) 0))))

(defun files ()
  (with-html-string
    (loop for s across (field (document *work*) "scenes") for id = (identity-of s) do
      (:button :class (if (equal id (scene-id *work*)) "row active" "row")
               :disabled (run-id *work*) :data-act "open" :data-key id :draggable "true"
               :data-drag (concatenate 'string "@" id)
        (:span :class "instance" (glyph #x25c7)) (label-of s)
        (when (equal id (field (document *work*) "entry")) (:small "Entry"))))
    (loop for op across (lisp-graphics/studio/recipes:operations) do
      (:button :class "row" :data-act "generate" :data-key (identity-of op) :disabled (run-id *work*)
               :title "Generate a mesh scene and add an instance"
               (:span (glyph #x2b21)) (field op "label") (:small "+")))
    (when (rig-info)
      (:button :id "figure" :class "row" :data-act "figure" :disabled (run-id *work*)
        :title "Add this figure to the current scene. Press F to frame it."
        (:span (glyph #x2659)) (field (rig-info) "name") (:small "+")))))

(defun tabs-bar ()
  (with-html-string
    (cond ((lisp-graphics/studio/model::motion *work*) (:b "Motion review"))
          ((run-id *work*) (:b (label-of (find-scene (document *work*) (run-id *work*)))))
          (t (loop for (id) in (tabs *work*) do
               (button "open" (label-of (find-scene (document *work*) id))
                       :key id :active (equal id (scene-id *work*))))
             (button "new" "+" :key "tab" :title "New scene")))))

(defun bottom ()
  (with-html-string
    (dolist (op '("output" "history"))
      (button op (string-capitalize op) :active (equal op (panel *work*))))
    (:div :class "fill")
    (:span :id "notice" :role "status" (first (messages *work*)))))

(defun panels ()
  "Refresh Help, Output or History without replacing the Inspector or changing selection."
  (let ((w *work*))
    (object "header" (header) "bottom" (bottom)
            "help-panel" (if (equal (panel w) "guide") (lisp-graphics/studio/guide:render) "")
            "log" (with-html-string
                    (when (member-of (panel w) '("output" "history"))
                      (dolist (line (if (equal (panel w) "output") (messages w) (mapcar #'first (past w))))
                        (:div line)))))))

(defun draw (focus)
  "Render the main workspace fragments and state flags for a browser update."
  (let* ((w *work*)
         (out (object "actions" (actions) "tree" (tree) "tools" (tools)
            "files" (files) "tabs" (tabs-bar)
            "axes" (or (lisp-graphics/studio/overlays:axes) "")
            "title" (format nil "~A - LGE Studio" (label-of (document w)))
            "mode" (cond ((lisp-graphics/studio/model::motion w) "Motion") ((paused w) "Paused") ((run-id w) "Playing")
                         ((lisp-graphics/studio/pose:active-p)
                          (format nil "~A / ~A" (if (original w) "Original" "Pose")
                                  (aref (field (rig-info) "joints") (joint w))))
                         ((original w) "Source poses") (t "Orthographic"))
            "paused" (if (paused w) 1 0)
            "hint" (cond ((lisp-graphics/studio/model::motion w) "Recorded pose    /    Orbit or pick a part    /    F8 returns to editing")
                         ((paused w) "Pick an actor    /    Drag the timeline to seek    /    Resume returns to Live")
                         ((run-id w) "Click game for input    /    WASD  Walk    /    E  Activate    /    F8  Stop")
                         ((lisp-graphics/studio/pose:active-p) (lisp-graphics/studio/pose:hint))
                         (t "Right drag  Orbit    /    Middle drag  Pan    /    Wheel  Zoom    /    F  Frame"))
            "playing" (if (run-id w) 1 0) "dirty" (if (dirty-p) 1 0) "focus" (if focus 1 0))))
    (maphash (lambda (key value) (setf (gethash key out) value)) (panels))
    out))
