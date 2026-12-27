(in-package #:lisp-graphics/studio/native)

(defun studio-scenes ()
  (let ((scenes (field (document *work*) "scenes")))
    (rows "scenes"
          (loop for sc across scenes for id = (identity-of sc) for here = (equal id (scene-id *work*))
                collect (ui:button
                         (ui:row (list (studio-icon :scene (if here :accent :subtle) 17)
                                       (studio-text (label-of sc) (if here "strong body" "body"))
                                       (when (equal id (field (document *work*) "entry"))
                                         (studio-text "Entry" "tiny accent" 39)))
                                 :height 32 :gap 6 :align :center)
                         :id (title "open-~A" id) :on-activate :open :value id :accessible-name (label-of sc)
                         :style (if here :selected :item) :width :grow :height 32))
          34 :height (min 136 (* 34 (length scenes))))))

(defun studio-tree-row (n depth children)
  (let* ((key (identity-of n)) (here (equal key (selected *work*))) (closed (member-of key (folded *work*))))
    (ui:row
     (list (studio-space (min 64 (* depth 14)))
           (if children
               (ui:button (studio-icon (if closed :right :down) :subtle 14)
                          :id (title "fold-~A" key) :on-activate :studio-fold :value key
                          :accessible-name (if closed "Expand" "Collapse") :style :quiet :class "clean" :width 18 :height 30)
               (studio-space 18))
           (ui:button
            (ui:row (list (studio-symbol n) (studio-text (label-of n) (if here "strong accent body" "body"))
                          (when here (studio-icon :dot :accent 14)))
                    :gap 6 :align :center :height 30)
            :id (title "node/~A" key) :on-activate :choose :value key :accessible-name (label-of n)
            :on-drop :drop-on-node :subject key
            :style (if here :selected :item) :class (if here "flat marked" "flat") :width :grow :height 30))
     :height 32 :align :center)))

(defun studio-outline ()
  (let ((children (object)))
    (loop for n across (nodes) do (push n (gethash (field n "parent") children)))
    (labels ((branch-rows (n depth)
               (let* ((key (identity-of n)) (kids (field children key)))
                 (cons (list n depth kids)
                       (unless (member-of key (folded *work*))
                         (loop for child in (reverse kids) append (branch-rows child (1+ depth))))))))
      (let ((items (coerce (branch-rows (aref (nodes) 0) 0) 'vector)))
        (ui:list-view "node" (length items) 32
                      (lambda (index) (apply #'studio-tree-row (aref items index))))))))

(defun scene-sound-assets (app)
  (let* ((panel (scene-resources (app:root app))) (project (panel-project panel)))
    (when project
      (loop for form in (studio:project-resources project) for resource = (image-resource form)
            when (and resource (member :sound (resource:makes resource))) collect (studio:resource-name form)))))

(defun place-sound (app name parent)
  (unless (member-of name (scene-sound-assets app)) (error "The selected sound is no longer available."))
  (unless (equal parent (selected *work*)) (command "choose" "key" parent))
  (if (equal "Sound" (kind (node)))
      (command "property" "key" "sound" "value" name)
      (command "child" "kind" "Sound" "name" (string-capitalize name) "props" (object "sound" name))))

(defmethod ui:handle-action ((scene editor-scene) (verb (eql :attach-sound)) event)
  (place-sound (ui:host scene) (ui:event-value event) (selected *work*)))
(defmethod ui:handle-action ((scene editor-scene) (verb (eql :drop-on-node)) event)
  (let ((from (ui:event-value event)) (parent (ui:event-subject event)))
    (cond ((uiop:string-prefix-p "sound/" from) (place-sound (ui:host scene) (subseq from 6) parent))
          ((uiop:string-prefix-p "node/" from) (command "drop" "key" (subseq from 5) "value" parent)))))

(defun scene-sound-shelf (app)
  (let ((sounds (scene-sound-assets app)))
    (when sounds
      (ui:column
       (list (studio-text "Sounds   /   Drag to a node" "tiny strong")
             (rows "sound-assets"
                   (loop for name in sounds collect
                     (studio-button (title "sound/~A" name) name :attach-sound name :grow :icon :audio :style :button))
                   34 :height (min 102 (* 34 (length sounds)))))
       :height (+ 24 (min 102 (* 34 (length sounds))))))))

(defun studio-hierarchy (desk app)
  (ui:column
   (list (studio-heading "Scenes" (studio-text (princ-to-string (length (field (document *work*) "scenes"))) "tiny subtle" 22))
         (studio-scenes) (studio-rule)
         (studio-heading "Hierarchy" (studio-text (princ-to-string (length (nodes))) "tiny subtle" 28))
         (studio-button "find-node" "Find a node..." :studio-find nil :grow :icon :search :style :button)
         (studio-outline)
         (scene-sound-shelf app)
         (ui:menu "add" "+   Add child" (child-choices) :width :grow)
         (scene-panels desk :left))
   :width :grow :padding 12 :height :grow :gap 8 :class "panel"))

(defmethod ui:handle-action ((scene editor-scene) (verb (eql :studio-fold)) event)
  (command "fold" "key" (ui:event-value event)))
(defmethod ui:handle-action ((scene editor-scene) (verb (eql :studio-find)) event)
  (declare (ignore event))
  (ui:dialog scene
             (lambda ()
               (ui:column
                (list (studio-heading "Find a node")
                      (ui:finder :id "studio-search" :items (map 'list #'identity-of (nodes))
                                 :label-of (lambda (key) (label-of (node key)))
                                 :hint-of (lambda (key) (kind (node key)))
                                 :on-choose :choose :prompt "Search by name" :w :grow :h :grow)
                      (studio-button "cancel" "Cancel" :cancel nil :grow))
                :class "bar" :height :grow :gap 8 :padding 14))
             :id "find" :width 442 :height 416))

(defun studio-subject (key)
  (let ((stamp (draft:context (writer *work*))))
    (setf (gethash "scene" stamp) (scene-id *work*) (gethash "node" stamp) (selected *work*))
    (object "key" key "context" stamp)))

(defun studio-transform ()
  (ui:row
   (loop for key in '("x" "y" "z") for tint in '(:danger :success :accent)
         collect (ui:row
                  (list (ui:label (string-upcase key) :style (list :font-weight "bold" :color tint) :width 19)
                        (ui:text-field (json:stringify (value (node) key)) :id (title "edit-~A" key)
                                       :on-commit :property :subject (studio-subject key) :height 30 :width :grow))
                  :height 32 :align :center))
   :height 34 :gap 7))

(defun studio-link (n label)
  (ui:button
   (ui:row (list (studio-symbol n) (studio-text (label-of n) "body")
                 (studio-text label "tiny subtle" 90) (studio-icon :right :accent 13))
           :height 32 :align :center :gap 5)
   :accessible-name (label-of n) :id (title "jump-~A-~A" label (identity-of n))
   :on-activate :choose :value (identity-of n) :style :button :width :grow :height 34))

(defmethod ui:handle-action ((scene editor-scene) (verb (eql :connect-event)) event)
  (command "target" "value" (ui:event-value event) "context" (ui:event-subject event)))

(defun studio-connections (n)
  (let ((to (field n "target"))
        (event (second (assoc (kind n) '(("Gate" "Opened") ("Guard" "Noticed") ("Switch" "Used")
                                        ("Sound" "Cue") ("Zone" "Crossed") ("Touch" "Touched") ("Move" "Arrived") ("Patrol" "Finished") ("Wait" "Elapsed")) :test #'equal)))
        (from (loop for other across (nodes) when (equal (field other "target") (identity-of n)) collect other)))
    (when (or to from event)
      (append (list (studio-rule) (studio-heading "Event links"))
              (loop for other in from collect (studio-link other "Input"))
              (when to (list (studio-link (node to) "Output")))
              (when event
                (list (ui:row
                       (list (studio-text event "tiny subtle" 73)
                             (ui:choice (cons '("" "No receiver")
                                              (loop for receiver across (nodes)
                                                    when (and (not (eq n receiver)) (doc:kind-receive (doc:kind-of (kind receiver))))
                                                      collect (list (identity-of receiver) (label-of receiver))))
                                        (or to "") :id "event-target" :on-change :connect-event
                                        :subject (field (studio-subject "target") "context") :width :grow))
                       :height 34 :align :center)))))))

(defun studio-origin (key)
  (field (draft:resolve-property (writer *work*) (scene-id *work*) (selected *work*) key) "origin"))

(defun studio-setting (key)
  (let* ((subject (studio-subject key)) (origin (and (field (node) "source") (studio-origin key))) (local (equal origin "override")))
    (ui:row
     (list (ui:property-row (title "edit-~A" key) (scene-property key) (value (node) key)
                            :on-change :property :subject subject :label-width (if (member-of key '("drive" "gainBy" "pitchBy")) 100 63))
           (when (field (node) "source")
             (if local
                 (ui:button "Reset" :id (title "reset-~A" key) :on-activate :studio-reset :subject subject
                            :accessible-name (title "Reset ~A" key) :style :quiet :class "link clean" :width 59 :height 26)
                 (studio-text (if (equal origin "inherited") "Source" "Default") "subtle tiny" 59))))
     :height 34 :align :center :gap 6)))
(defmethod ui:handle-action ((scene editor-scene) (verb (eql :studio-reset)) event)
  (let ((subject (ui:event-subject event)))
    (command "revert" "key" (field subject "key") "context" (field subject "context"))))

(defun actor-assets (app actor)
  (let* ((panel (scene-resources (app:root app))) (project (panel-project panel)))
    (when project
      (loop for key in '("image" "sound")
            for name = (property actor key)
            for form = (and (stringp name) (plusp (length name)) (resource-called panel name))
            for resource = (and form (image-resource form))
            when form collect
              (studio-button (title "open-~A-asset" key) (title "Open asset   /   ~A" name)
                             :open-scene-asset
                             (d:reference (studio:project-path project (studio:resource-file form)) :resource name
                                          :image (when resource (resource:published-revision resource)))
                             :grow :style :button :class "link")))))

(defmethod ui:handle-action ((scene editor-scene) (verb (eql :open-scene-asset)) event)
  (when (and (running) (not (paused *work*))) (command "pause"))
  (open-picked-asset (ui:host scene) (ui:event-value event)))

(defun terrain-tool (app)
  (let ((brush (ui:control-state app "terrain-tool")))
    (when (and brush (not (running)) (eq :scene (desk-page (desk app)))
               (equal (first brush) (scene-id *work*)) (equal (second brush) (selected *work*))
               (equal (kind (node)) "Terrain"))
      (third brush))))

(defun terrain-tools (app)
  (let ((mode (terrain-tool app)))
    (flet ((tools (choices)
             (ui:row (loop for (id label) in choices
                           collect (ui:button label :id (title "terrain-~(~A~)" id) :on-activate :terrain :value id
                                              :style (if (eq mode id) :selected :button) :width :grow))
                     :height 31 :gap 4)))
      (list (studio-section "Ground brush" "9 x 9")
            (tools '((:raise "Raise") (:lower "Lower") (:level "Level")))
            (tools '((:paint "Paint") (:erase "Erase") (:done "Done")))
            (studio-copy (if mode "Drag on the ground. Release to apply the stroke. Esc to cancel."
                             "Each step lifts the ground by 0.2. Paint uses the swatch below."))))))

(defmethod ui:handle-action ((scene editor-scene) (verb (eql :terrain)) event)
  (let ((app (ui:host scene)) (op (ui:event-value event)))
    (setf (ui:control-state app "terrain-stroke") nil
          (ui:control-state app "terrain-tool") (unless (eq op :done) (list (scene-id *work*) (selected *work*) op)))))

(defun terrain-input (app kind u v)
  (when (eq kind :down)
    (setf (ui:control-state app "terrain-stroke") (list (field (studio-subject "cells") "context"))))
  (let* ((stroke (ui:control-state app "terrain-stroke"))
         (hit (and stroke (first (lisp-graphics/studio/viewport:hits-at (object "x" u "y" v "frame" rt:*frame*))))))
    (when (and hit (equal (frame:hit-path hit) (selected *work*)))
      (let ((index (lisp-graphics/scene/build:terrain-cell (actor-at) (frame:hit-point hit))))
        (when index (pushnew index (cdr stroke)))))
    (when (eq kind :up)
      (setf (ui:control-state app "terrain-stroke") nil)
      (when (and stroke (not (cdr stroke))) (note "Drag across the visible surface of the selected terrain."))
      (when (cdr stroke)
        (let ((after (lisp-graphics/scene/build:terrain-stroke (actor-at) (cdr stroke) (terrain-tool app))))
          (unless (equalp after (value (node) "cells"))
            (command "property" "key" "cells" "value" after "context" (first stroke))))))))

(defun terrain-marks (app view)
  (let ((stroke (cdr (ui:control-state app "terrain-stroke"))) (actor (actor-at)))
    (unless stroke (return-from terrain-marks))
    (destructuring-bind (x y w h) view
      (p:with-clip (p:*surface* x y w h)
        (when (lisp-graphics/scene/play:smooth-ground-p actor)
          (let ((points (lisp-graphics/scene/play:ground-surface actor)))
            (dolist (i stroke)
              (multiple-value-bind (u v) (studio-project actor 0 view (subseq points (* i 3) (* (1+ i) 3)))
                (p:circle p:*surface* u v 5 (ui:ink :accent))))))
        (loop for box in (funcall (doc:kind-draw (doc:kind-of "Terrain")) actor) for i from 0
              when (member i stroke) do (multiple-value-bind (u v)
                     (studio-project actor (* .5 (aref box 5)) view (subseq box 1 4))
                   (p:circle p:*surface* u v 6 (ui:ink :base))
                   (p:circle p:*surface* u v 4 (ui:ink :accent))))))))

(defun placement-tools (app n)
  (let* ((parent (field n "parent"))
         (copies (ui:control-state app "arrange-copies" 3)) (gap (ui:control-state app "arrange-gap" 2))
         (expanded (ui:control-state app "arrange-pane"))
         (siblings (when expanded
                     (loop for m across (nodes)
                           when (and (not (eq m n)) (equal parent (field m "parent")) (property (actor-at (identity-of m)) "x"))
                             collect (list (identity-of m) (label-of m))))))
    (when parent
      (append
        (list (studio-button "arrange" "Arrange placements" :arrange :toggle :grow :icon (if expanded :down :right)))
        (when expanded
          (list
            (ui:row
              (list (ui:number-field copies :id "arrange-count" :unit "copies" :low 1 :high 64 :step 1
                                     :on-change :arrange :subject :count :width :grow)
                    (ui:number-field gap :id "arrange-gap" :unit "gap" :low .01 :high 1000 :step .25
                                     :on-change :arrange :subject :gap :width :grow))
              :gap 4 :height 32)
            (ui:row (loop for mode in '("row" "column" "scatter") collect
                      (ui:button (string-capitalize mode) :id (title "arrange-~A" mode) :on-activate :arrange
                                 :subject :copy :value mode :width :grow)) :gap 4 :height 32)
            (when siblings
              (ui:row
                (loop for axis in '("x" "y" "z") collect
                  (ui:menu (title "align-~A" axis) (title "Align ~A" (string-upcase axis))
                           (loop for (key name) in siblings collect (list name :align-placement (list axis key))) :width :grow))
                :gap 4 :height 32))))))))

(defmethod ui:handle-action ((scene editor-scene) (verb (eql :arrange)) event)
  (let ((app (ui:host scene)) (v (ui:event-value event)))
    (case (ui:event-subject event)
      (:count (setf (ui:control-state app "arrange-copies") (round (studio-number v))))
      (:gap (setf (ui:control-state app "arrange-gap") (studio-number v)))
      (:copy (command "arrange" "key" v "count" (ui:control-state app "arrange-copies" 3)
                      "gap" (ui:control-state app "arrange-gap" 2)))
      (t (setf (ui:control-state app "arrange-pane") (not (ui:control-state app "arrange-pane")))))))

(defmethod ui:handle-action ((scene editor-scene) (verb (eql :align-placement)) event)
  (destructuring-bind (axis key) (ui:event-value event) (command "arrange" "key" axis "value" key)))

(defmethod ui:handle-action ((scene editor-scene) (verb (eql :share-setting)) event)
  (command "share" "key" (ui:event-value event)))

(defun studio-properties (app n)
  (let* ((src (field n "source"))
         (keys (loop for schema across (field (catalogue) (kind n)) for key = (aref schema 0)
                     when (or (numberp (value n key)) (stringp (value n key))) collect key))
         (xyz (every (lambda (k) (member-of k keys)) '("x" "y" "z")))
         (settings (remove-if (lambda (k) (or (equal k "yaw") (and xyz (member-of k '("x" "y" "z"))))) keys)))
    (append
     (list (ui:row (list (studio-text "Name" "subtle tiny" 63)
                         (ui:text-field (label-of n) :id "edit-name" :on-commit :name :height 30 :width :grow))
                   :height 34 :align :center))
     (when (equal (kind n) "Patrol")
       (list (studio-copy "Give sibling Zones this route number and set their order. Red marks a blocked stop.")))
     (when (equal (kind n) "Terrain") (terrain-tools app))
     (pose-fields app)
     (actor-assets app (actor-at))
     (when src
       (list (ui:row (list (studio-text "Source" "subtle tiny" 63)
                           (studio-button "source" (title "~A    ->" (label-of (find-scene (document *work*) src)))
                                      :open src :grow :class "link" :height 30))
                     :height 34 :align :center)))
     (when (and src (plusp (hash-table-count (props n))))
       (list (ui:menu "share-setting" "Use as source default"
                      (loop for key in (sort (loop for key being the hash-keys of (props n) collect key) #'string<)
                            collect (list (title "Share ~A" key) :share-setting key)) :width :grow)))
     (when (or xyz (member-of "yaw" keys))
       (list (studio-rule) (studio-heading "Transform")
             (when xyz (studio-transform))
             (when (member-of "yaw" keys) (studio-setting "yaw"))))
     (when xyz (placement-tools app n))
     (when settings
       (append (list (studio-rule)
                     (studio-heading (kind-name (kind n)) (when src (studio-text "Instance settings" "tiny subtle" 118))))
               (loop for key in settings collect (studio-setting key))))
     (when (equal (kind n) "Gate")
       (list (ui:row
              (list (studio-icon :gate :accent 18)
                    (studio-text (title "Opens in ~,2F s" (/ 1d0 (value n "speed"))) "body strong")
                    (studio-text (if (equal (studio-origin "speed") "override") "Local speed" "Full travel") "tiny accent" 89))
              :class "well" :align :center :height 40 :padding 7 :gap 5)))
     (studio-connections n)
     (when (field (source) "asset") (list (ui:embed (scene-mesh (app:root app)) :w :grow :h (mesh-panel-height))))
     (let ((rows (consumer-rows)) (expanded (ui:control-state app "studio-consumers")))
       (when rows
         (append (list (studio-rule)
                       (studio-button "consumers" (title "Moves with it   (~D)" (1- (length rows)))
                                  :studio-consumers nil :grow :icon (if expanded :down :right)))
                 (when expanded (rest rows))))))))

(defmethod ui:handle-action ((scene editor-scene) (verb (eql :studio-consumers)) event)
  (declare (ignore event))
  (let ((app (ui:host scene))) (setf (ui:control-state app "studio-consumers") (not (ui:control-state app "studio-consumers")))))

(defun studio-inspector (app)
  (let ((n (node)))
    (ui:column
     (list (studio-heading "Inspector" (studio-text (if (field n "source") "Instance" "Node") "tiny subtle" 66))
           (ui:row (list (studio-symbol n 24) (studio-text (label-of n) "title accent" :grow 32))
                   :gap 7 :height 34 :align :center)
           (ui:box (remove nil (studio-properties app n)) :id (title "properties/~A/~A" (scene-id *work*) (selected *work*))
                   :height :grow :width :grow
                   :style '(:overflow "scroll" :gap "6px" :padding "0 10px 0 0" :flex-direction "column"))
           (scene-panels (desk app) :right)
           (ui:row (list (tool-button "copy" "Duplicate" :grow :button (not (field n "parent")))
                         (tool-button "remove" "Delete" 91 :quiet (not (field n "parent")))) :gap 6 :height 34))
     :width :grow :class "panel" :padding 14 :gap 8 :height :grow)))
