(defpackage #:lisp-graphics/ui/runtime
  (:use #:cl)
  (:documentation "Internal control implementation and host protocol.")
  (:local-nicknames (#:core #:lisp-graphics/core) (#:w #:lisp-graphics/ui/widget) (#:l #:lisp-graphics/ui/layout) (#:p #:lisp-graphics/ui/property))
  (:export #:entry-placed #:app-backend #:compose-tree #:paint-tree #:present #:accepts-text-p #:ui-scene #:app-scene #:view #:action #:shortcut #:blur #:request-close
           #:render-content #:decorate #:entry-node #:entry-parent #:role #:enabled #:id
           #:embed #:entry-scene #:focusable-p #:decorated-p #:widget-role
           #:wheel-steps #:visible-range #:rail-width #:pointer-shape #:incremental-p
           #:host-kind #:accessible #:contents #:control-state #:viewer-context #:app-mods #:shift-p #:control-key-p #:application #:make-app #:app-width #:app-height #:app-theme
           #:app-frame #:app-focus #:app-hover #:app-window #:app-device #:app-value
           #:app-surface #:app-quit #:app-overlay #:app-inspect #:invalidate
           #:handle #:control #:row #:column #:button #:caption
           #:field #:scroll #:gap #:menu #:dialog #:virtual-list #:theme #:ink
           #:snapshot #:target #:bounds #:center #:event-log
           #:begin-recording #:stop-recording #:selection #:inspect-at
           #:text-input #:clipboard #:text-extent #:focus #:compose-overlay
           #:app-render #:app-decorate #:app-blur #:app-recording #:app-mx #:app-my #:app-tick #:app-view #:app-key #:app-handler #:app-on-close
           #:app-events #:app-controls #:app-inspecting #:app-scale #:app-active #:app-overlay-id))
(in-package #:lisp-graphics/ui/runtime)

(defparameter *dark*
  '(:base #x10141d :bar #x191f2b :panel #x151b26 :raised #x252d3b :edge #x303b4c
    :text #xe9eff8 :subtle #x9faec2 :accent #x81deca :accent-bg #x20413e
    :hover #x2b3749 :press #x334e58 :warn #xffbf78 :link #xaebeff :dark #x10212a))
(defparameter *light*
  '(:base #xe9eef2 :bar #xffffff :panel #xf5f8fb :raised #xe3eaf2 :edge #xcbd6e1
    :text #x162536 :subtle #x506278 :accent #x126c61 :accent-bg #xd1eee6
    :hover #xdce6f0 :press #xcce1e6 :warn #x964719 :link #x485ea5 :dark #xffffff))
(defun theme (&optional (name :dark) &rest overrides)
  "Build a :DARK or :LIGHT palette with keyword overrides such as :ACCENT #x195e97."
  (append overrides (copy-list (ecase name (:dark *dark*) (:light *light*)))))
(defclass ui-scene (core:scene) ()
  (:documentation "A scene capable of presenting a widget tree on a host."))
(defstruct (application (:include lisp-graphics/app/context:context) (:conc-name app-) (:constructor make-app
    (&key (backend (make-instance 'core:headless)) (scene (make-instance 'ui-scene)) view handler key render decorate blur minimum tick request-close on-close value (title "LGE") (width 1180) (height 740)
          (theme (theme)) (fixture nil))))
  backend scene title view handler key render decorate blur minimum tick request-close on-close value width height theme fixture
  window device surface (scale 1) (pw 0) (ph 0) quit
  wheel-target (wheel-remainder 0) pointer-shape cursors
  (frame 0) controls hover active focus overlay overlay-id inspect inspecting
  (scrolls (make-hash-table :test 'equal)) (mx 0) (my 0) drag
  edit-binding edit-owner edit-action edit-text (editing "") (caret 0) (anchor 0) (composition "") (offset 0)
  events recording (log nil) (last-time 0)
  (clock 0) (motions (make-hash-table :test 'equal)) hovered pointed reduced-motion (playing -1)
  (inks (make-hash-table :test 'equal))
  (mods 0) (states (make-hash-table :test 'equal)))
(defmethod print-object ((host application) stream)
  (print-unreadable-object (host stream :type t :identity t)
    (format stream "~A ~Dx~D" (app-title host) (app-width host) (app-height host))))
(defvar *variables* nil "The style variables of the widget being drawn.")
(defun read-ink (value)
  (p:read-value (p:find-style-property :color) value))
(defun variable-ink (key)
  (when *variables* (cdr (assoc (concatenate 'string "--" (string-downcase key)) *variables* :test #'equal))))
(defun ink (app key)
  (if (or (integerp key) (and (typep key 'sequence) (= 4 (length key)))) key
      (let ((own (variable-ink key)))
        (if own
            (let* ((inks (app-inks app))
                   (color (or (gethash own inks) (setf (gethash own inks) (read-ink own)))))
              (if (and (keywordp color) (not (eq key color))) (ink app color) color))
            (or (getf (app-theme app) key) (error "Unknown theme color ~S" key))))))
(setf (documentation 'w:widget-id 'function) "The id NODE was given.")
(setf (documentation 'make-app 'function)
      "Create an application around :SCENE with optional :TITLE, :WIDTH, :HEIGHT and :THEME.
Supply a UI-SCENE with a VIEW method or a :VIEW callback. RUN opens the window.")
(defun invalidate (app)
  "Request another render of the application's scene after a model or theme change."
  (core:invalidate (app-scene app)))
(defgeneric view (scene host)
  (:documentation "Return the root widget for SCENE. Compose children with ROW, COLUMN or EMBED.")
  (:method ((scene ui-scene) (host application)) (funcall (app-view host) host)))
(defgeneric action (scene host verb argument)
  (:documentation "Handle a control's VERB on its owning scene. Specialize on (EQL :ADD), for example.")
  (:method ((scene ui-scene) (host application) verb argument)
    (when (app-handler host) (funcall (app-handler host) host verb argument))))
(defgeneric shortcut (scene host event)
  (:method ((scene ui-scene) (host application) event)
    (when (app-key host) (funcall (app-key host) host event))))
(defgeneric blur (scene host)
  (:method ((scene ui-scene) (host application))
    (when (app-blur host) (funcall (app-blur host) host))))
(defgeneric typing-lost (scene host text)
  (:documentation "Called when a field with TEXT typed in it is no longer shown.")
  (:method (scene host text) (declare (ignore scene host text))))
(defgeneric request-close (scene host)
  (:method ((scene ui-scene) (host application))
    (if (app-request-close host) (funcall (app-request-close host) host)
        (setf (app-quit host) t))))
(defgeneric render-content (scene host device command)
  (:documentation "Draw what SCENE shows under its controls, with DEVICE into COMMAND.")
  (:method ((scene ui-scene) (host application) device command)
    (when (app-render host) (funcall (app-render host) host device command))))
(defgeneric decorate (scene host)
  (:method ((scene ui-scene) (host application))
    (when (app-decorate host) (funcall (app-decorate host) host))))
(defgeneric decorated-p (scene host)
  (:method ((scene ui-scene) (host application)) (app-decorate host)))
(defmethod core:leave ((scene ui-scene) (host application))
  (when (and (eq scene (app-scene host)) (app-on-close host))
    (funcall (app-on-close host) host)))

(w:defwidget control
  "The widget every control is made from. Add to it with DEFWIDGET."
  (role :type symbol :help "What it is to someone who cannot see it, and which rules match it.")
  (title :help "What it says, or its name when it draws something else.")
  (style :type symbol :help "The built-in look to start from.")
  (disabled :help "Shown but not usable.") (checked :help "Whether a choice is on.")
  (placeholder :help "Shown in an empty field.")
  (act :help "Called with the host and the pressed control instead of sending a message.")
  (painter :help "Draws it, given the host and X Y WIDTH HEIGHT.")
  (drag :help "The message sent while it is dragged.") (drop :help "The message sent when something is dropped on it.")
  (rows :type (or null (integer 0)) :help "How many rows a list has.") (row-height :type (or null (real 1)) :unit :px) (build :help "Makes the row at an index."))
(w:defwidget region (owner :help "The component that made what is inside."))
(defmethod w:node-text ((node control))
  (and (null (control-painter node)) (member (control-role node) '(:label :button :field)) (control-title node)))
(defmethod l:measure-content ((node control) font width children)
  (declare (ignore font width children))
  (cond ((eq :field (control-role node)) (multiple-value-bind (w h lines) (call-next-method) (declare (ignore w)) (values 140 h lines)))
        ((and (eq :grow (p:value (w:node-values node) :width)) (null (w:node-children node)))
         (multiple-value-bind (w h lines) (call-next-method) (declare (ignore w)) (values 0 h lines)))
        (t (call-next-method))))
(defgeneric viewer-context (scene)
  (:method ((host application)) host)
  (:method (scene)
    (let ((viewer (lisp-graphics/app/runtime:controls lisp-graphics/app/runtime:*viewer*)))
      (if (typep viewer 'application) viewer (core:context scene)))))
(defun embed (scene &key (w :grow) (h :grow))
  "Compose a mounted child view in the current layout. Its controls keep their owner."
  (let ((host (viewer-context scene)))
    (unless (and (core:parent scene) (typep host 'application))
      (error "Attach and mount ~S before including its view" scene))
    (region :owner scene :children (list (core:observed (scene :view) (view scene host))) :align :stretch :w w :h h)))
(defun row (children &rest args)
  "Lay out CHILDREN horizontally. NIL omits a child. Use :GAP for spacing and :PAD for insets."
  (apply #'w:box :dir :row :align :stretch :children (remove nil children) args))
(defun column (children &rest args)
  "Stack CHILDREN vertically. Set :W and :H to :GROW to fill available space."
  (apply #'w:box :dir :column :align :stretch :children (remove nil children) args))
(defun control-state (host id &optional default)
  "What this viewer has done to control ID, such as how wide a pane was dragged."
  (gethash id (app-states host) default))
(defun (setf control-state) (value host id &optional default)
  (declare (ignore default))
  (setf (gethash id (app-states host)) value))
(defun shift-p (host) (logtest (app-mods host) 3))
(defun control-key-p (host) (logtest (app-mods host) #xcc0))
(defgeneric contents (node host)
  (:documentation "The children a widget has for this viewer. Specialize it for a widget made of other widgets.")
  (:method ((node w:node) host) (declare (ignore host)) (w:node-children node)))
(defun gap ()
  "Empty space that takes whatever room is left."
  (w:box :h :grow :w :grow))
(defun button (id title action &key (style :button) (h 34) w disabled arg)
  "Create a button with a unique string ID. Activation sends ACTION and ARG to its scene."
  (control :id id :role :button :title title :on action :style style :disabled disabled
           :arg arg :h h :w w))
(defun caption (title &key (h 24) w (style :caption) fg)
  "Display a text label. Use :STYLE :HEADING for a section title."
  (control :role :label :style style :title title :fg fg :h h :w w))
(defun field (id title action &key (h 34) w arg)
  "Create a single-line editor with initial text TITLE. Enter commits and Escape cancels."
  (control :id id :title title :role :field :on action :arg arg :h h :w w))
(defgeneric host-kind (backend)
  (:documentation "Which marked style rules BACKEND uses, :SDL or :BROWSER.")
  (:method (backend) (declare (ignore backend)) :sdl))
(defgeneric accessible (node)
  (:documentation "What someone who cannot see NODE is told, as :ROLE, :NAME, :VALUE, :LOW, :HIGH, :CHECKED, :EXPANDED, :SELECTED and :DISABLED.")
  (:method ((node w:node)) (let ((title (control-title node))) (list :role (let ((role (widget-role node))) (unless (member role '(:group :label :canvas :picture :image :scroll)) role)) :name title)))
  (:method ((node control))
    (append (when (member (control-role node) '(:canvas :picture :image)) (list :role :img))
            (when (eq :scroll (control-role node)) (list :role :group))
            (when (control-disabled node) (list :disabled t)) (when (eq :selected (control-style node)) (list :selected t))
            (call-next-method))))
(defgeneric incremental-p (scene)
  (:documentation "Can the host retain unchanged pixel bands between frames of this scene?")
  (:method (scene) (declare (ignore scene)) nil))

(defgeneric pointer-shape (scene node)
  (:method (scene node)
    (declare (ignore scene))
    (let ((shape (p:value (w:node-values node) :cursor)))
      (if (eq shape :auto) (case (widget-role node) (:button :pointer) (:field :text) (otherwise :default)) shape))))

(defun wheel-steps (app target delta)
  "Accumulate fractional wheel deltas for a discrete control. Never transfer momentum between controls."
  (unless (equal target (app-wheel-target app))
    (setf (app-wheel-target app) target (app-wheel-remainder app) 0))
  (multiple-value-bind (steps remainder) (truncate (+ delta (app-wheel-remainder app)))
    (setf (app-wheel-remainder app) remainder)
    steps))

(defun visible-range (count height step offset &optional reveal)
  "Bound a list to whole rows and optionally expose a selected index."
  (let* ((capacity (max 0 (floor height step)))
         (maximum (max 0 (- count capacity)))
         (first (if reveal (max (- (1+ reveal) capacity) (min offset reveal)) offset)))
    (values (max 0 (min maximum first)) capacity maximum)))

(defun rail-width (available preferred minimum content)
  "Reserve CONTENT pixels for the main view before fitting a navigation rail."
  (let ((room (- available content)))
    (if (< room minimum) 0 (min preferred room))))

(defun virtual-list (id count height build &key (h :grow) w)
  "BUILD receives a zero-based row index. Only visible rows are materialized."
  (assert (and (typep count '(integer 0 *)) (typep height '(integer 1 *))))
  (control :id id :role :scroll :rows count :row-height height :build build :h h :w w))
(defun scroll (id items height &key (h :grow) w)
  "Present ITEMS in a scrolling list with row height HEIGHT. Use VIRTUAL-LIST for lazy rows."
  (let ((v (coerce items 'vector)))
    (virtual-list id (length v) height (lambda (i) (aref v i)) :h h :w w)))
(defstruct (entry (:constructor entry (node bounds rect parent placed scene &optional inverse local)))
  node bounds rect parent placed scene inverse local)
(defun local-point (entry x y)
  "X Y in the coordinates a turned or scaled widget was laid out in."
  (if (and entry (entry-inverse entry)) (l:map-point (entry-inverse entry) x y) (values x y)))
(defun over-p (entry x y)
  (if (entry-inverse entry) (multiple-value-call #'within (entry-local entry) (local-point entry x y)) (within (bounds entry) x y)))
(defun id (entry) (when entry (w:widget-id (entry-node entry))))
(defgeneric widget-role (node)
  (:documentation "What kind of control NODE is, such as :BUTTON or :FIELD.")
  (:method ((node w:node))
    (or (control-role node) (and (w:widget-on node) :button)
        (and (w:widget-id node) (eq :scroll (p:value (w:node-values node) :overflow)) :scroll) :group)))
(defun role (entry) (when entry (widget-role (entry-node entry))))
(defun bounds (entry) (entry-bounds entry))
(defun target (app id)
  "Find a visible control by ID after layout. Return NIL if it is outside the active layer."
  (when id (find id (app-controls app) :test #'equal :key #'id)))
(defun center (entry)
  (destructuring-bind (x y w h) (bounds entry)
    (values (+ x (floor w 2)) (+ y (floor h 2)))))
(defun within (rect x y) (l:contains-point-p rect x y))
(defun inspect-at (app x y)
  (find-if (lambda (it) (over-p it x y)) (app-controls app)))
(defun selection (app) (values (min (app-caret app) (app-anchor app)) (max (app-caret app) (app-anchor app))))
(defgeneric scroll-extent (node placed)
  (:documentation "How tall everything in a scrolling widget is.")
  (:method ((node w:node) placed) (if placed (l:placed-extent placed) 0))
  (:method ((node control) placed) (if (control-rows node) (* (control-rows node) (control-row-height node)) (call-next-method))))
(defun scroll-limit (entry) (max 0 (- (scroll-extent (entry-node entry) (entry-placed entry)) (fourth (entry-rect entry)))))
(defun scroll-to (app entry amount)
  (setf (gethash (id entry) (app-scrolls app)) (round (max 0 (min amount (scroll-limit entry))))))
(defun scroll-at (app entry) (gethash (id entry) (app-scrolls app) 0))
(defun thumb (app entry)
  (destructuring-bind (x y width height) (entry-rect entry)
    (let* ((limit (scroll-limit entry)) (len (min height (max 26 (floor (* height height) (+ height limit))))))
      (when (plusp limit)
        (list (+ x width -9) (+ y (round (* (scroll-at app entry) (- height len)) limit)) 8 len)))))
(declaim (ftype function focus))
(defun dialog (app id view width height &optional x y owner)
  (focus app nil)
  (setf (app-drag app) nil)
  (setf (app-overlay app) (and view (list view width height x y owner))
        (app-overlay-id app) id (app-active app) nil (app-focus app) nil)
  (invalidate app))
(defun menu (app id choices)
  (destructuring-bind (x y w h) (bounds (target app id))
    (declare (ignore w))
    (dialog app id (lambda (a) (declare (ignore a))
                     (column choices :pad 8 :gap 4 :bg :panel :w :grow :h :grow))
            214 (+ 12 (* 38 (length choices))) x (+ y h 4))))

(defmethod lisp-graphics/app/runtime:make-host ((root ui-scene) width height)
  (make-app :scene root :width width :height height))
