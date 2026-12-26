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

(defun studio-hierarchy (desk app)
  (ui:column
   (list (studio-heading "Scenes" (studio-text (princ-to-string (length (field (document *work*) "scenes"))) "tiny subtle" 22))
         (studio-scenes) (studio-rule)
         (studio-heading "Hierarchy" (studio-text (princ-to-string (length (nodes))) "tiny subtle" 28))
         (studio-button "find-node" "Find a node..." :studio-find nil :grow :icon :search :style :button)
         (studio-outline)
         (ui:menu "add" "+   Add child" (child-choices) :width :grow)
         (scene-panels desk :left))
   :width (min 264 (max 226 (round (ui:size app) 5))) :padding 12 :height :grow :gap 8 :class "panel"))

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

(defun studio-connections (n)
  (let ((to (field n "target"))
        (from (loop for other across (nodes) when (equal (field other "target") (identity-of n)) collect other)))
    (when (or to from)
      (append (list (studio-rule) (studio-heading "Event links"))
              (loop for other in from collect (studio-link other "Input"))
              (when to (list (studio-link (node to) "Output")))))))

(defun studio-origin (key)
  (field (draft:resolve-property (writer *work*) (scene-id *work*) (selected *work*) key) "origin"))

(defun studio-setting (key)
  (let* ((subject (studio-subject key)) (origin (and (field (node) "source") (studio-origin key))) (local (equal origin "override")))
    (ui:row
     (list (ui:property-row (title "edit-~A" key) (scene-property key) (value (node) key)
                            :on-change :property :subject subject :label-width 63)
           (when (field (node) "source")
             (if local
                 (ui:button "Reset" :id (title "reset-~A" key) :on-activate :studio-reset :subject subject
                            :accessible-name (title "Reset ~A" key) :style :quiet :class "link clean" :width 59 :height 26)
                 (studio-text (if (equal origin "inherited") "Source" "Default") "subtle tiny" 59))))
     :height 34 :align :center :gap 6)))
(defmethod ui:handle-action ((scene editor-scene) (verb (eql :studio-reset)) event)
  (let ((subject (ui:event-subject event)))
    (command "revert" "key" (field subject "key") "context" (field subject "context"))))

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
     (pose-fields)
     (when src
       (list (ui:row (list (studio-text "Source" "subtle tiny" 63)
                           (studio-button "source" (title "~A    ->" (label-of (find-scene (document *work*) src)))
                                      :open src :grow :class "link" :height 30))
                     :height 34 :align :center)))
     (when (or xyz (member-of "yaw" keys))
       (list (studio-rule) (studio-heading "Transform")
             (when xyz (studio-transform))
             (when (member-of "yaw" keys) (studio-setting "yaw"))))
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
     :width (min 352 (max 308 (round (ui:size app) 4))) :class "panel" :padding 14 :gap 8 :height :grow)))
