(in-package #:lisp-graphics/studio/native)

(defparameter *workspaces*
  '((:project "studio" "Project" :group :projects :assets :changes :checks :actions :notes :handoff :recovery :build)
    (:interface "Design" "Interface" :interface :interface :running-page)
    (:scene "Scene" "Scene" :cube :scene :walk :takes :drafts :mesh)
    (:art "Art" "Art" :art :art-page :pixels :canvas :art)
    (:audio "Audio" "Audio" :audio :patterns :sound)
    (:code "Code" "Code" :code :lisp-page :scripts :workshop :lisp :help)))

(defparameter *workspace-editors*
  '((:interface "Windows" interface-page) (:running-page "Running" running-page)
    (:art-page "Drawings" art-page) (:lisp-page "Lisp" lisp-page)
    (:scene "Edit") (:walk "Walk") (:pixels "Sprites") (:canvas "Tile stages")
    (:workshop "Parameters") (:patterns "Patterns")))

(defun workspace-tool (desk)
  (case (desk-page desk)
    (:studio (desk-panel desk))
    (:design (first (find (type-of (designer-page (designer desk))) *workspace-editors* :key #'third)))
    (otherwise (desk-page desk))))

(defun tool-workspace (tool)
  (find-if (lambda (workspace) (member tool (cddddr workspace))) *workspaces*))

(defun workspace-start (desk area)
  (or (getf (desk-last-tools desk) area)
      (case area
        (:art (if (and (desk-project desk) (designer-window (desk-designer desk))) :art-page :pixels))
        (:code (if (desk-project desk) :lisp-page :scripts))
        (otherwise (fifth (assoc area *workspaces*))))))

(defmethod ui:handle-action ((scene editor-scene) (verb (eql :navigate)) event)
  (let* ((desk (scene-desk scene)) (tool (ui:event-value event))
         (class (third (assoc tool *workspace-editors*)))
         (current (workspace-tool desk)) (area (first (tool-workspace current))))
    (when (member area '(:art :audio :code))
      (setf (getf (desk-last-tools desk) area) current))
    (when (and (eq tool current) (not (eq tool :interface)))
      (return-from ui:handle-action))
    (cond (class
           (unless (eq :design (desk-page desk)) (act scene :page :design))
           (let ((designer (designer desk)))
             (perform designer :page (page-of designer class))))
          ((assoc tool *panels*)
           (unless (eq :studio (desk-page desk)) (act scene :page :studio))
           (when (eq tool :assets) (setf (asset-kind (scene-resources scene)) nil))
           (act (scene-production scene) :select tool))
          (t (act scene :page tool)))))

(defun workspace-tab (desk area current width locked)
  (destructuring-bind (key id label icon &rest tools) area
    (declare (ignore tools))
    (let ((active (eq key current)))
      (ui:button (if (< width 1100) label
                     (ui:row (list (studio-icon icon (if active :accent :subtle) 17)
                                   (studio-text label (if active "body accent strong" "body") nil))
                             :align :center :justify :center :height 34 :gap 6))
                 :id id :accessible-name label :on-activate :navigate
                 :value (if (and active (member key '(:art :audio :code)))
                            (workspace-tool desk) (workspace-start desk key))
                 :disabled locked :class "clean" :style (if active :selected :tab)
                 :height 34 :width (+ (if (< width 1100) 17 48) (* 8 (length label)))))))

(defun pages (app)
  (let* ((desk (desk app)) (page (desk-page desk)) (scene (eq page :scene))
         (width (ui:size app)) (wide (>= width 1100)) (locked (or (running) (desk-preview desk)))
         (current (first (tool-workspace (workspace-tool desk))))
         (system (and (desk-project desk) (designer-system (desk-designer desk)))))
    (ui:row
     (append
      (list (studio-icon :logo nil 26)
            (when (>= width 960)
              (ui:column (list (studio-text (or system (label-of (document *work*))) "strong body" :grow 20)
                               (studio-text (if system "Lisp project" "Scene file") "tiny subtle" :grow 18))
                         :width (if (>= width 1260) 158 98) :height 38)))
      (loop for area in *workspaces* collect (workspace-tab desk area current width locked))
      (list (ui:gap)
            (when (and scene (< width 980) (not locked))
              (ui:button "Outline" :id "outline" :on-activate :outline :width 74))
            (unless (or locked (eq page :walk)) (history-button desk :undo))
            (unless (or locked (eq page :walk) (< width 800)) (history-button desk :redo))
            (when (and locked (>= width 960))
              (studio-text "Stop to switch tools" "tiny subtle" 132))
            (when scene
              (if (running)
                  (studio-button "stop" "Stop   F8" :command "stop" 108 :icon :stop :ink :dark :class "stop")
                  (studio-button "save" (if (>= width 1220) "Save scene" "Save") :command "save"
                                 (if (>= width 1220) 99 58) :style :button)))
            (when (and scene (not locked))
              (studio-button "run" (if wide "Play   F6" "Play") :command "run" (if wide 104 74)
                             :icon :play :ink :dark :class "go"))))
     :height 58 :gap 4 :class "bar inset" :align :center)))

(defun workspace-link (key current)
  (let ((name (second (or (assoc key *workspace-editors*) (assoc key *panels*)))))
    (studio-button (cond ((eq key :running-page) "design-running") ((eq key :scene) "edit-scene")
                         ((assoc key *panels*) (string-downcase key)) (t (string-capitalize key)))
                   name :navigate key (+ 19 (* 8 (length name)))
                   :style (if (eq key current) :selected :quiet) :height 30)))

(defun workspace-navigation (app)
  (let* ((desk (desk app)) (tool (workspace-tool desk)) (area (tool-workspace tool))
         (expanded (studio-scene-p app)))
    (unless (or (running) (desk-preview desk)
                (and (eq (first area) :interface)
                     (not (page-shown-p (page-of (designer desk) 'running-page)))))
      (ui:row
       (append (loop for key in (cddddr area) collect (workspace-link key tool))
               (list (ui:gap)
                     (when expanded (studio-tools app))
                     (case (first area)
                       (:project
                        (let ((kind (and (eq tool :assets) (asset-kind (scene-resources (app:root app))))))
                          (when kind
                            (studio-button "back-to-tool" (cond ((< (ui:size app) 860) "Back")
                                                               ((eq kind :map) "Back to Art") (t "Back to Audio"))
                                           :navigate (workspace-start desk (if (eq kind :map) :art :audio))
                                           (if (< (ui:size app) 860) 54 118)))))
                       (:audio (studio-button "scores" "Project assets  /  Scores  >" :asset-kind :score 194))
                       (:art (studio-button "maps" "Project assets  /  Maps  >" :asset-kind :map 188)))))
       :height (if expanded 48 42) :gap 3 :class "panel inset" :align :center))))
