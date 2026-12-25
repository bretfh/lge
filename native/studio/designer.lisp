(in-package #:lisp-graphics/studio/native)

(defun design-commit-control (session operation id &rest args)
  (multiple-value-bind (doc selected)
      (apply #'b:edit-design (design-session-document session) operation id args)
    (commit-design session doc selected)))

(defun design-place (session destination kind &optional moving)
  (multiple-value-bind (node parent) (b:find-control (design-session-document session) destination)
    (let ((container (member (getf node :kind) '(:row :column))))
      (unless (equal moving destination)
        (design-commit-control session (if moving :move :add)
                               (if container destination (getf parent :id))
                               (or moving kind) (and (not container) destination))))))

(defun design-drop (session destination from)
  (cond ((uiop:string-prefix-p "design-add-" from)
         (let ((kind (find (subseq from 11) (b:control-kinds) :key #'string-downcase :test #'equal)))
           (when kind (design-place session destination kind))))
        ((uiop:string-prefix-p "design-tree-" from) (design-place session destination nil (subseq from 12)))
        ((uiop:string-prefix-p "design-pick-" from) (design-place session destination nil (subseq from 12)))))

(defun design-shift (session amount)
  (let ((id (design-session-selected session)))
    (multiple-value-bind (node parent) (b:find-control (design-session-document session) id)
      (let* ((kids (getf parent :children)) (index (position node kids)))
        (when (and index (<= 0 (+ index amount) (1- (length kids))))
          (design-commit-control session :move (getf parent :id) id
                                 (getf (nth (+ index (if (minusp amount) -1 2)) kids) :id)))))))

(defun design-target (session id text prefix &key (w :grow) (h 32) (style :item))
  (a:control :role :button :id (title "design-~A-~A" prefix id) :on '(:design :select)
             :arg id :title text :drop (list :design :drop id)
             :style (if (equal id (design-session-selected session)) :selected style) :w w :h h))

(defun control-tree (session)
  (let ((items nil))
    (b:walk-controls
     (design-session-document session)
     (lambda (node parent depth)
       (declare (ignore parent))
       (let ((id (getf node :id)))
         (push (design-target session id (title "~VA~A   ~A" (* 4 depth) ""
                                               (case (getf node :kind)
                                                 (:column "▤") (:row "▥") (:button "▣")
                                                 (:label "T") (:picture "◩") (t "□"))
                                               id) "tree") items))))
    (append (list (db-heading "VIEW TREE")) (nreverse items)
            (list (db-heading "ADD CONTROL"))
            (loop for (a b) on (b:control-kinds) by #'cddr
                  collect (apply #'db-row
                                 (loop for k in (list a b) when k collect
                                   (db-button (title "add-~(~A~)" k)
                                              (title "+ ~A" (string-capitalize k)) :add k)))))))

(defun layout-fields (session)
  (let* ((n (b:find-control (design-session-document session) (design-session-selected session)))
         (kind (getf n :kind)) (container (member kind '(:column :row))))
    (append
     (list (db-field "id" "ID" :prop (getf n :id) :id))
     (unless (or container (eq kind :picture))
       (list (db-field "text" "Text" :prop (getf n :text) :text)))
     (loop for k in (if container '(:width :height :gap :padding) '(:width :height))
           collect (db-field (string-downcase k) (string-capitalize k) :prop (getf n k 0) k))
     (when container
       (list (db-field "align" "Align" :prop (getf n :align :stretch) :align)
             (db-field "justify" "Justify" :prop (getf n :justify :start) :justify)))
     (when (member kind '(:button :field))
       (list (db-heading (if (eq kind :button) "ON ACTIVATE" "ON COMMIT"))
             (db-field "action" "Action" :prop (getf n :action) :action)
             (db-button "handler" "Open handler" :handler)))
     (when (eq kind :picture) (list (db-button "edit-art" "Edit source art" :tab :art)))
     (unless (eq n (getf (design-session-document session) :root))
       (list (db-row (db-button "earlier" "Earlier" :shift -1)
                     (db-button "later" "Later" :shift 1))
             (db-button "delete" "Delete subtree" :delete)))
     (list (db-button "source" "Edit view.lisp" :file :view)))))

(defun paint-design (app x y width height)
  "Paint the running view's widgets, then use their clipped bounds for editing.
Preview controls cannot dispatch project events or capture Studio input."
  (let* ((session (designer (a:app-value app)))
         (tree (or (design-session-tree session)
                   (setf (design-session-tree session) (b:design-view (design-session-document session)))))
         (selection (design-session-selected session))
         (state (design-session-state session))
         (css:*preview* (lambda (name)
                          (when (and (equal name selection) (not (eq state :normal)))
                            (list (string-downcase state)))))
         (controls (a:app-controls app)) (focus (a:app-focus app))
         (s (a:app-surface app)) (accent (a:ink app :accent))
         placed outline)
    (unwind-protect
         (progn
           (setf (a:app-controls app) nil (a:app-focus app) nil)
           (setf placed (a:compose-tree app tree x y width height)))
      (setf (a:app-controls app) controls (a:app-focus app) focus))
    (setf (design-session-inspected session) nil)
    (layout:walk-visible
     placed
     (lambda (p bounds parent)
       (let* ((node (layout:placed-node p)) (id (css:name-of node)))
         (if (null id) parent
             (let* ((target (design-target session id "" "pick"))
                    (item (a::entry target bounds (layout:rectangle p) parent p (a:app-scene app))))
               (push item (a:app-controls app))
               (when (equal selection id)
                 (setf outline bounds (design-session-inspected session) node))
               item))))
     (list x y width height))
    (when outline
      (destructuring-bind (u v w h) outline
        (p:rect s u v w h #x1575e2 0 2)
        (dolist (left (list u (+ u w)))
          (dolist (top (list v (+ v h)))
            (p:rect s (- left 3) (- top 3) 6 6 #x1575e2)
            (p:rect s (- left 2) (- top 2) 4 4 accent)))))))

(defun design-selector (session)
  (let* ((id (design-session-selected session))
         (node (b:find-control (design-session-document session) id))
         (class (first (remove "" (uiop:split-string (getf node :class "")) :test #'equal)))
         (state (design-session-state session)))
    (title "~A~A" (if (and class (eq (design-session-scope session) :class))
                      (title ".~A" class) (title "#~A" id))
           (if (eq state :normal) "" (title ":~(~A~)" state)))))

(defun apply-style-edit (session key value)
  (commit-design session (b:edit-rule (design-session-document session)
                                      (design-selector session) key value)))

(defun mode-button (name label op value active &optional disabled)
  (db-button name label op value (if (eq value active) :active :quiet) :grow disabled))

(defun style-property (key label local target)
  "Display the winning value in a muted field when the current rule inherits it."
  (let* ((computed (when target (getf (css:values-of target) key)))
         (shown (cond (local local) ((null computed) "")
                      ((and (integerp computed) (search "COLOR" (symbol-name key)))
                       (title "#~6,'0X" computed))
                      ((symbolp computed) (string-downcase computed))
                      (t computed)))
         (field (a:field (title "design-css-~(~A~)" key) (princ-to-string shown)
                         (list :design :css key) :w :grow)))
    (db-row (a:caption label :w 72 :style :small)
            (if (or local (not computed)) field
                (ui:styled field :style '(:color "#8696a7" :font-style "italic"))))))

(defun style-fields (session node)
  (let* ((selector (design-selector session))
         (rule (find selector (getf (design-session-document session) :styles)
                     :from-end t :key #'car :test #'equal))
         (class (getf node :class ""))
         (scope (if (find-if (lambda (c) (char/= c #\Space)) class)
                    (design-session-scope session) :id))
         (state (design-session-state session))
         (inspected (design-session-inspected session))
         (target (and inspected (equal (css:name-of inspected) (getf node :id)) inspected)))
    (append
     (list (db-field "class" "Class" :prop class :class)
           (db-row (mode-button "by-id" "This control" :scope :id scope)
                   (mode-button "by-class" "Class" :scope :class scope (equal "" class)))
           (apply #'db-row
                  (loop for k in '(:normal :hover :active :focus) for label in '("Base" "Hover" "Down" "Focus")
                        collect (mode-button (title "state-~(~A~)" k) label :state k state)))
           (a:caption selector :style :code :fg :accent :w :grow)
           (apply #'db-row
                  (loop for hex in '("#272a43" "#475cba" "#147769" "#da6446" "#ffb55c" "#fff3de")
                        for i from 0 collect
                        (ui:styled (db-button (title "fill-~D" i) "" :swatch hex)
                                   :style (list :background-color hex :border-radius 5)))))
     (loop for (key label) in '((:background-color "Fill") (:color "Text") (:border-radius "Radius")
                                (:border-color "Border") (:border-width "Stroke")
                                (:font-family "Font") (:font-size "Size") (:font-weight "Weight")
                                (:text-align "Align") (:font-style "Style"))
           collect (style-property key label (getf (cdr rule) key) target))
     (list (db-heading "COMPUTED STYLE"))
     (when target
       (loop for (k v) on (css:values-of target) by #'cddr
             collect (a:caption
                      (title "~(~A~)  ~A   ~A" k (if (and (numberp v) (search "COLOR" (symbol-name k)))
                                                   (title "#~6,'0X" v) v) (css:source-of target k))
                      :style :small :w :grow))))))

(defun control-fields (session)
  (let ((node (b:find-control (design-session-document session) (design-session-selected session)))
        (mode (design-session-mode session)))
    (list* (db-heading (title "~A    /    ~A" (getf node :kind) (getf node :id)))
           (db-row (mode-button "layout-tab" "Layout" :mode :layout mode)
                   (mode-button "style-tab" "Style" :mode :style mode))
           (if (eq mode :style) (style-fields session node) (layout-fields session)))))

(defun design-editor (desk session)
  (let* ((file (design-session-file session))
         (page (open-code desk (list session file) (current-design-source session)
                          (case file
                            (:view
                             (when (and (design-session-source session) (not (design-session-legacy session)))
                               (lambda (new old)
                                 (unless (equal old (design-session-source session))
                                   (error "View changed. Reload first."))
                                 (commit-design session
                                                (b:read-view new (design-session-name session)
                                                             (getf (design-session-document session) :name))
                                                nil new))))
                            (:actions (when (design-session-actions session)
                            (lambda (new old)
                              (unless (equal old (design-session-actions session))
                                (error "Actions changed. Reload first."))
                              (save-actions session new))))))))
    (when (design-session-jump session)
      (find-text page (shiftf (design-session-jump session) nil)))
    (editor-view page)))

(defun select-handler (session)
  "Offer a specialized method without regenerating the rest of actions.lisp."
  (let* ((n (b:find-control (design-session-document session) (design-session-selected session)))
         (key (getf n :action)) (text (design-session-actions session))
         (needle (title "(eql :~A)" key)))
    (unless text (error "Render the project first"))
    (unless (cl-ppcre:scan
             (title "(?i)\\(defmethod\\s+ui:handle-action\\s+\\(\\s*\\(\\w+\\s+main-view\\)\\s*\\([\\w-]+\\s+\\(eql :~A\\)" key)
             text)
      (save-actions session
                    (title "~A~%(defmethod ui:handle-action ((self main-view) (verb ~A) event)~%  (setf (last-action self) (list verb (ui:event-value event)))~A)~%"
                           text needle
                           (if (and (getf (design-session-document session) :bindings)
                                    (ignore-errors (b:find-control (design-session-document session) "title")))
                               (title "~%  (set-text self \"title\" (string-capitalize verb))")
                               ""))))
    (setf (design-session-tab session) :lisp (design-session-file session) :actions
          (design-session-jump session) needle)
    (note (title "Action :~A in actions.lisp" key))))

(defun design-file-list (session)
  (list* (db-heading "PROJECT")
         (loop for file in '(:view :actions)
               collect (db-button (title "file-~A" file)
                                  (case file (:view "view.lisp") (:actions "actions.lisp"))
                                  :file file (if (eq file (design-session-file session)) :selected :item)))))

(defun design-review-list (session)
  (list (db-heading "DESIGN REVIEW")
        (db-button "stage" "Inspect proposal" :stage)
        (db-button "accept" "Accept" :accept nil :primary :grow (null (design-session-proposal session)))
        (db-button "dismiss" "Dismiss" :dismiss)
        (a:caption "Read proposal.lisp" :style :small)
        (a:caption "beside view.lisp" :style :small)
        (a:caption "Accept is one undo." :style :small)))

(defun review-controls (session)
  (let ((proposal (design-session-proposal session)) (doc (design-session-document session)))
    (if proposal
        (a:row (loop for item in (list doc proposal) for label in '("Current" "Proposed")
                     collect (a:column
                              (list (db-heading label)
                                    (ui:picture (getf item :width) (getf item :height) (b:composite item) :height 130)
                                    (a:scroll (title "review-~A" label)
                                              (loop for text in (uiop:split-string (b:view-source item (design-session-name session)) :separator '(#\Newline))
                                                    collect (a:caption text :style :code)) 24))
                              :w :grow :h :grow :bg :panel :pad 8 :gap 4))
               :h :grow :w :grow :gap 6)
        (a:column (list (db-heading "COMPARE A TEAMMATE'S DESIGN")
                        (a:caption "Place their view.lisp here as proposal.lisp.")
                        (a:caption (namestring (design-session-directory session)) :style :small)
                        (a:caption "Inspect, then accept or dismiss. Hand-written code stays separate." :style :small))
                  :pad 18 :w :grow :h :grow :bg :panel))))

(defun design-rail (session side width items)
  (declare (ignore session))
  (a:column (list (a:scroll (title "design-rail-~A" side) items 38))
            :bg :panel :h :grow :pad 10 :w width))

(defun design-divider (side)
  (a:control :id (title "design-divider-~A" side) :role :separator :bg :edge
             :drag (list :design :divider side)
             :w (if (eq side :bottom) :grow 5) :h (if (eq side :bottom) 5 :grow)))

(defun design-middle (desk session)
  (cond ((design-session-instance session) (ui:embed (design-session-instance session)))
        (t (ecase (design-session-tab session)
             (:art (illustration-view session))
             (:interface
              (a:column (list (a:control :role :canvas :id "design-surface" :painter #'paint-design
                                         :w :grow :h :grow))
                        :pad 14 :w :grow :h :grow :bg :bar))
             (:review (review-controls session))
             (:lisp (design-editor desk session))))))

(defun running-action (instance)
  (let ((pkg (symbol-package (class-name (class-of instance)))))
    (when (find-symbol "LAST-ACTION" pkg)
      (uiop:symbol-call pkg "LAST-ACTION" instance))))

(defun design-workspace (app)
  (let* ((session (designer (a:app-value app))) (tab (design-session-tab session))
         (instance (design-session-instance session)) (doc (design-session-document session))
         (width (a:app-width app)) (right (member tab '(:art :interface)))
         (left-size (min (design-session-left session) (floor width 4)))
         (right-size (min (design-session-right session) (floor width 3))))
    (a:column
     (list
      (a:row
       (append
        (loop for k in '(:interface :art :lisp :review)
              collect (db-button (string-downcase k) (string-capitalize k) :tab k
                                 (if (eq k tab) :active :tab) 91 instance))
        (list (a:gap) (db-button "reload" "Reload" :reload nil :quiet 78 instance)
              (db-button "export" "Export" :export nil :button 74 instance)
              (unless (eq tab :lisp) (db-button "render" "Save" :save nil :button 78 instance))
              (db-button "run" (if instance "Stop" "Run Lisp") :run nil :primary 100)))
       :gap 4 :h 46 :pad 6 :bg :bar)
      (a:row
       (list
        (unless instance
          (design-rail session tab left-size
                       (ecase tab
                         (:art (layer-list session)) (:interface (control-tree session))
                         (:lisp (design-file-list session)) (:review (design-review-list session)))))
        (unless instance (design-divider :left))
        (design-middle (a:app-value app) session)
        (when (and right (not instance)) (design-divider :right))
        (when (and right (not instance))
          (design-rail session (title "props-~A" tab) right-size
                       (if (eq tab :art) (layer-fields session) (control-fields session)))))
       :h :grow :w :grow)
      (design-divider :bottom)
      (a:column
       (list (a:caption (title "~A   /   ~A" (getf doc :name) (design-session-directory session))
                        :style :small :fg :accent)
             (a:caption (cond (instance (title "Running   ~S" (ignore-errors (running-action instance))))
                              ((eq tab :lisp) "Ctrl+S saves   •   Ctrl+F finds   •   Run Lisp loads trusted code")
                              ((eq tab :art) "Link this composition by inserting Picture in Interface.")
                              ((and (eq tab :interface) (eq (design-session-mode session) :style))
                               "Italic values come from other rules. Enter applies a value. Clear it to remove the override.")
                              (t "Drop into a row or column, or before a control. Select to inspect. Edits save immediately."))
                        :style :small)
             (a:row (list (a:caption "REPL" :w 48 :style :small)
                          (a:field "design-repl" "" '(:design :eval) :w :grow)) :h 32 :w :grow)
             (a:scroll "design-console" (lines-of (design-session-output session)) 24))
       :h (min (floor (a:app-height app) 3) (design-session-bottom session))
       :gap 2 :bg :panel :pad 6))
     :h :grow :w :grow :gap 2)))

(defun design-property (session key arg)
  (let ((v (case key
             ((:width :height) (if (string-equal arg "grow") :grow (parse-integer arg)))
             ((:gap :padding) (parse-integer arg))
             ((:align :justify) (find arg '(:center :start :end :stretch) :test #'string-equal))
             (t arg))))
    (design-commit-control session :set (design-session-selected session) key v)))

(defun resize-design-dock (app session side arg)
  (destructuring-bind (kind x y &optional delta) arg
    (declare (ignore delta))
    (unless (eq kind :wheel)
      (ecase side
        (:left (setf (design-session-left session) (max 160 (min 450 x))))
        (:right (setf (design-session-right session) (max 190 (min 450 (- (a:app-width app) x)))))
        (:bottom (setf (design-session-bottom session) (max 72 (min 400 (- (a:app-height app) 36 y))))))
      (when (and (eq kind :up) (design-session-source session))
        (replace-design-text session ".layout"
                             (title "~D ~D ~D" (design-session-left session)
                                    (design-session-right session) (design-session-bottom session)))))))

(defun design-action (app action arg)
  (let* ((desk (a:app-value app)) (session (designer desk))
         (op (second action)) (key (third action)) (id (design-session-selected session)))
    (ecase op
      (:tab (reset-design-caches session) (setf (design-session-tab session) arg))
      (:run (if (design-session-instance session) (release-design session)
                (confirm-panel app "Run trusted actions.lisp with your permissions?" :design-run nil)))
      (:save (save-design session (design-session-document session)))
      (:reload (setf (desk-designer desk) (open-design *path*)))
      (:file (setf (design-session-tab session) :lisp (design-session-file session) arg))
      (:select (setf (design-session-selected session) arg (design-session-state session) :normal
                     (design-session-scope session) :id))
      (:mode (setf (design-session-mode session) arg (design-session-state session) :normal))
      (:scope (setf (design-session-scope session) arg))
      (:state (setf (design-session-state session) arg))
      (:css (apply-style-edit session key arg))
      (:swatch (apply-style-edit session :background-color arg))
      (:picture (when (eq :up (first arg)) (setf (design-session-selected session) key)))
      (:handler (select-handler session))
      (:export (confirm-panel app "Build a native app using trusted actions.lisp?" :design-export nil))
      (:eval
       (evaluate-form arg)
       (setf (design-session-output session) *console*))
      (:drop (design-drop session key arg))
      (:add (design-place session id arg))
      (:shift (design-shift session arg))
      (:delete (design-commit-control session :delete id))
      (:prop (design-property session key arg))
      (:divider (resize-design-dock app session key arg))
      (:stroke (art-gesture app session arg))
      (:layer (setf (design-session-layer session) arg))
      (:tool (setf (design-session-tool session) arg))
      (:size (setf (design-session-size session) (the (integer 1 128) (parse-integer arg))))
      (:color (setf (design-session-color session)
                    (the (unsigned-byte 24) (parse-integer (string-left-trim "#" arg) :radix 16))))
      (:png (export-illustration session))
      ((:stage :accept :dismiss) (design-proposal session op))
      ((:layer-prop :new-layer :remove-layer :order :blend :lock :visible :clip :canvas-size)
       (edit-layer session op arg key)))))
