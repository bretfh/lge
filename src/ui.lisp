(defpackage #:lisp-graphics/ui
  (:use #:cl)
  (:documentation "Subclass COMPONENT and specialize VIEW and HANDLE-ACTION.
Compose controls with ROW, COLUMN and BOX, and style them with STYLESHEET. IDs
are unique across the visible tree. DEFWIDGET makes a new kind of control.
Use WITH-VIEW to exercise the same input routing without a window.")
  (:local-nicknames (#:rt #:lisp-graphics/ui/runtime)
                    (#:core #:lisp-graphics/core)
                    (#:widget #:lisp-graphics/ui/widget) (#:l #:lisp-graphics/ui/layout) (#:p #:lisp-graphics/paint)
                    (#:style #:lisp-graphics/ui/property) (#:presentation #:lisp-graphics/ui/presentation))
  (:import-from #:lisp-graphics/ui/widget #:defwidget #:widget-id)
  (:import-from #:lisp-graphics/ui/property #:properties #:register-style-property)
  (:export #:placed-widget #:grid-tracks #:text-baselines #:inside-rectangle-p)
  (:export #:paint-pixels #:paint-area #:blur-at #:pixel-patch #:patch-pixel #:inside-mask-p)
  (:export #:drawing-layer #:typeset-layer #:read-drawing #:drawing-form #:drawing-png)
  (:export #:defwidget #:properties #:register-style-property #:box #:surface #:image #:chart #:print-pdf #:print-document)
  (:export #:split #:tabs #:dock #:menu #:tree #:table #:finder #:property-grid #:property-row #:thumbnails #:timeline
           #:check #:slider #:choice #:number-field #:number-preview #:progress #:viewport #:property-editor #:control-state)
  (:import-from #:lisp-graphics/ui/events #:event #:event-id #:event-value #:event-subject #:make-event)
  (:import-from #:lisp-graphics/core #:attach #:detach #:invalidate)
  (:import-from #:lisp-graphics/ui/runtime #:embed #:control-state)
  (:import-from #:lisp-graphics/ui/style #:styled #:stylesheet #:computed-style #:explain-style)
  (:export #:styled #:stylesheet #:computed-style #:explain-style)
  (:import-from #:lisp-graphics/ui/runtime #:gap #:control #:contents #:widget-role #:accepts-text-p #:focusable-p #:accessible)
  (:import-from #:lisp-graphics/ui/layout #:deliver #:measure-content)
  (:import-from #:lisp-graphics/ui/presentation #:paint-content)
  (:export #:gap #:control #:contents #:widget-role #:accepts-text-p #:focusable-p #:accessible #:deliver #:measure-content #:paint-content #:content-box)
  (:export #:host #:dialog #:close-dialog #:dialog-open-p #:focus #:focused #:clipboard #:modifiers #:bounds #:size #:quit #:quit-p
           #:ink #:drawing-size #:paint-view #:place-control #:open-view #:close-view #:shortcut #:blur #:typing-lost #:request-close
           #:decorate #:make-event #:editing #:scroll-to #:control-at #:highlight #:hovered #:pressed #:pointer #:widget-id)
  (:export #:component #:view #:handle-action #:event #:event-id #:event-value #:event-subject
           #:row #:column #:label #:button #:text-field #:attach #:detach #:embed #:invalidate
           #:with-view #:send-input #:click #:control-info #:list-view #:picture #:composite))
(in-package #:lisp-graphics/ui)

(defclass component (rt:ui-scene) ()
  (:documentation "A mounted owner of interactive state. Return a fresh tree from VIEW."))

(defgeneric view (component)
  (:documentation "Build one widget tree. Use EMBED for an attached child component."))

(defgeneric handle-action (component verb event)
  (:documentation "Specialize VERB with an EQL keyword. EVENT carries the control ID,
subject and value. After dispatch the component is invalidated for rendering."))

(defmethod rt:view ((self component) host)
  (declare (ignore host))
  (view self))

(defmethod rt:action ((self component) host verb event)
  (declare (ignore host))
  (handle-action self verb (if (typep event 'event) event (make-event nil nil event))))

(defmethod core:handle-event ((self component) (verb symbol))
  (when (keywordp verb)
    (handle-action self verb (make-event nil nil nil))
    (core:invalidate self)
    t))

(defgeneric shortcut (component event)
  (:documentation "Answer a key no control took, as (:KEY CODE MODIFIERS) or (:KEY-UP CODE MODIFIERS). Only the root is asked.")
  (:method ((component component) event) (declare (ignore event)) nil))
(defmethod rt:shortcut ((self component) host event) (declare (ignore host)) (shortcut self event))
(defgeneric blur (component)
  (:documentation "Called on the root when its window loses the keyboard.")
  (:method ((component component)) nil))
(defmethod rt:blur ((self component) host) (declare (ignore host)) (blur self))
(defgeneric typing-lost (component text)
  (:documentation "Called on the root when the field holding uncommitted TEXT disappears.")
  (:method ((component component) text) (declare (ignore text))))
(defmethod rt::typing-lost ((self component) host text) (declare (ignore host)) (typing-lost self text))
(defgeneric request-close (component)
  (:documentation "Called on the root when someone closes its window. The method here calls QUIT. Ask first in your own.")
  (:method ((component component)) (setf (rt:app-quit (rt:viewer-context component)) t)))
(defmethod rt:request-close ((self component) host)
  (if (rt::app-request-close host) (call-next-method) (request-close self)))

(defun label (text &key (height 24) width (style :caption) foreground class stylesheet)
  "Display TEXT without handling input. Sizes are logical pixels."
  (styled (rt:caption text :h height :w width :style (if (consp style) :caption style) :fg foreground)
          :class class :stylesheet stylesheet :style (when (consp style) style)))

(defun list-view (id count row-height build &key (width :grow) (height :grow))
  "Scroll COUNT rows under stable string ID. BUILD receives the zero-based
index of each visible row and returns its view. ROW-HEIGHT is in logical pixels."
  (check-type id string)
  (check-type count (integer 0 *))
  (check-type row-height (integer 1 *))
  (rt:virtual-list id count row-height
                   (lambda (i)
                     (let ((child (funcall build i)))
                       (if (widget:widget-w child) child
                           (widget:box :dir :column :children (list child)
                                       :align :stretch :h :grow :w :grow))))
                   :w width :h height))

(defun picture (columns rows rectangles &key (width :grow) (height :grow))
  "Scale an ordered list of (X Y WIDTH HEIGHT RGB) rectangles to this widget.
Coordinates live in a COLUMNS by ROWS artboard. RGB is a packed integer.
An optional sixth value is opacity from 0 to 255.
RECTANGLES can also be a registered drawing keyword, resolved when the view is built."
  (when (keywordp rectangles)
    (setf rectangles (composite (lisp-graphics/resource:value rectangles))))
  (check-type columns (integer 1 *))
  (check-type rows (integer 1 *))
  (rt:control :role :picture :w width :h height
              :arg (list columns rows rectangles)))

(defun map-picture (node box clip emit)
  "Map artboard edges once for both presenters. Clip after scaling."
  (destructuring-bind (columns rows rectangles) (widget:widget-arg node)
    (destructuring-bind (x y w h) box
      (destructuring-bind (cx cy cw ch) clip
        (let ((scale (min (/ w columns) (/ h rows))))
          (incf x (round (- w (* columns scale)) 2))
          (incf y (round (- h (* rows scale)) 2))
          (setf w (* columns scale) h (* rows scale)))
        (flet ((px (i) (+ x (round (* i w) columns)))
               (py (i) (+ y (round (* i h) rows))))
          (loop for (u v width height rgb alpha) in rectangles
                for left = (max cx (px u)) for top = (max cy (py v))
                for right = (min (+ cx cw) (px (+ u width)))
                for bottom = (min (+ cy ch) (py (+ v height)))
                when (and (< left right) (< top bottom))
                  do (funcall emit left top (- right left) (- bottom top) rgb (/ (or alpha 255) 255))))))))

(defun button (label &key id on-activate on-drop value subject disabled accessible-name
                          (height 34) width (style :button) class stylesheet)
  "Create a button with string ID. Click, Enter or Space sends ON-ACTIVATE
to its owner with VALUE and SUBJECT. Disabled controls ignore activation.
LABEL is a string, or a view with an ACCESSIBLE-NAME. ON-DROP is sent when
something is dropped on it, with the ID of what was dropped."
  (check-type id string)
  (check-type on-activate (and keyword (not null)))
  (unless (or (stringp label) accessible-name) (error "Button ~S holds a view and needs an ACCESSIBLE-NAME" id))
  (styled (rt:control :id id :role :button :title (if (stringp label) label accessible-name) :on on-activate
                      :arg (make-event id subject value)
                      :drop (when on-drop (lambda (host item from) (rt:action (rt:entry-scene item) host on-drop (make-event id subject from))))
                      :children (unless (stringp label) (list label))
                      :disabled disabled :h height :w width :style (if (consp style) :button style))
          :class class :stylesheet stylesheet :style (when (consp style) style)))

(defun text-field (text &key id on-commit subject (height 34) width class stylesheet style)
  "Edit a string. Enter sends ON-COMMIT with the new text and original SUBJECT.
Escape cancels. Convert units or numbers in the handler."
  (check-type id string)
  (check-type text string)
  (check-type on-commit (and keyword (not null)))
  (styled (rt:field id text on-commit :arg (make-event id subject nil) :h height :w width)
          :class class :stylesheet stylesheet :style style))

(defun container (direction children gap padding width height background align justify class stylesheet style)
  (styled (widget:box :dir direction :children (remove nil children) :gap gap :pad padding
                      :w width :h height :bg background :align align :justify justify)
          :class class :stylesheet stylesheet :style style))
(defun row (children &key (gap 0) (padding 0) (width :grow) height background class stylesheet style
                          (align :stretch) (justify :start))
  "Lay out CHILDREN left to right, skipping NIL. GAP and PADDING are logical
pixels. Use :GROW for WIDTH or HEIGHT to share the available space."
  (container :row children gap padding width height background align justify class stylesheet style))
(defun column (children &key (gap 0) (padding 0) (width :grow) height background class stylesheet style
                             (align :stretch) (justify :start))
  "Lay out CHILDREN top to bottom, skipping NIL. GAP and PADDING are logical
pixels. Use :GROW for WIDTH or HEIGHT to share the available space."
  (container :column children gap padding width height background align justify class stylesheet style))
(defun box (children &key id width height class stylesheet style)
  "Hold CHILDREN with no look or arrangement of its own. Give it both with a rule or STYLE."
  (styled (widget:box :id id :children (remove nil (if (listp children) children (list children))) :w width :h height :align :stretch)
          :class class :stylesheet stylesheet :style style))

(defwidget (drawing rt:control)
  (draw :help "Draws it. Called without arguments.")
  (columns :type (or null (real 1)) :help "How many units wide the drawing is.")
  (rows-high :type (or null (real 1)) :help "How many units high the drawing is.")
  (sampling :type (member :linear :nearest) :default :linear :help "How it is scaled.")
  (fit :type (member :contain :fill) :default :contain :help "Whether its units stay square or fill the surface.")
  (on-pointer :help "The message sent for each pointer press, move and release.")
  (on-wheel :help "The message sent when the wheel turns over it."))
(defvar *drawing-size* nil)
(defun drawing-size ()
  "The width and height of the surface being drawn, in its own units."
  (values-list *drawing-size*))

(defun surface (draw &key id columns rows (width :grow) (height :grow) (sampling :linear) (fit :contain) on-pointer on-wheel subject accessible-name class stylesheet style)
  "Show what the function DRAW draws. COLUMNS and ROWS are the size of its own
units, or leave them out for logical pixels. FIT :FILL stretches them to the
whole surface, and :CONTAIN keeps them square. ON-POINTER is sent (:DOWN X Y
:BUTTON 1 :PRESSURE 1.0), then :MOVE and :UP, in those units. ON-WHEEL is sent
(:WHEEL X Y AMOUNT)."
  (check-type draw (or function symbol))
  (when (or on-pointer on-wheel) (check-type id string))
  (styled (drawing :id id :role :canvas :title accessible-name :draw draw :columns columns :rows-high rows :sampling sampling :fit fit
                   :on-pointer on-pointer :on-wheel on-wheel :arg subject :w width :h height)
          :class class :stylesheet stylesheet :style style))

(defun drawing-frame (node placed)
  "Where a drawing starts and the size of its units."
  (multiple-value-bind (x y w h) (l:content-box placed)
    (let* ((columns (or (drawing-columns node) w)) (rows (or (drawing-rows-high node) h)) (across (if (plusp columns) (/ w columns) 1)) (down (if (plusp rows) (/ h rows) 1)))
      (unless (eq :fill (drawing-fit node)) (setf across (min across down) down across))
      (values (+ x (/ (- w (* columns across)) 2)) (+ y (/ (- h (* rows down)) 2)) across down))))
(defmethod presentation:paint-content ((node drawing) app surface placed visible)
  (declare (ignore visible))
  (let ((draw (drawing-draw node)))
    (multiple-value-bind (x y w h) (l:content-box placed)
      (when (and (plusp w) (plusp h))
        (let ((*drawing-size* (list (or (drawing-columns node) w) (or (drawing-rows-high node) h))))
          (cond ((null (drawing-columns node)) (p:with-group (surface :matrix (list 1 0 0 1 x y)) (funcall draw)))
                ((eq :fill (drawing-fit node))
                 (multiple-value-bind (left top across down) (drawing-frame node placed)
                   (p:with-clip (surface x y w h) (p:with-group (surface :matrix (list across 0 0 down left top)) (funcall draw)))))
                (t (p:with-stage (surface x y w h (drawing-columns node) (drawing-rows-high node) :nearest (eq :nearest (drawing-sampling node))) (funcall draw)))))))))
(defmethod l:deliver ((node drawing) scene placed event)
  (when (and (drawing-on-wheel node) (eq :wheel (first event)))
    (destructuring-bind (x y amount) (rest event)
      (multiple-value-bind (left top across down) (drawing-frame node placed)
        (rt:action scene (rt:viewer-context scene) (drawing-on-wheel node)
                   (make-event (widget:widget-id node) (widget:widget-arg node) (list :wheel (/ (- x left) across) (/ (- y top) down) amount)))))
    (return-from l:deliver t))
  (when (and (drawing-on-pointer node) (member (first event) '(:down :move :up)))
    (destructuring-bind (kind x y &optional (button 1) (pressure 1.0)) event
      (multiple-value-bind (left top across down) (drawing-frame node placed)
        (rt:action scene (rt:viewer-context scene) (drawing-on-pointer node)
                   (make-event (widget:widget-id node) (widget:widget-arg node)
                               (list kind (/ (- x left) across) (/ (- y top) down) :button button :pressure pressure))))
      t)))

(defwidget (still rt:control)
  (source :help "A PNG file or a resource.")
  (fit :type (member :contain :cover :fill :none) :default :contain :help "How it fills its box.")
  (region :help "The part to show, as X Y WIDTH HEIGHT in its own pixels.")
  (sampling :type (member :linear :nearest) :default :linear :help "How it is scaled."))
(defun image (source &key id width height (fit :contain) region (sampling :linear) accessible-name class stylesheet style)
  "Show an image. SOURCE is a PNG file or a resource name. Left out, WIDTH and HEIGHT are its own.
One that cannot be read shows a crossed box."
  (styled (still :id id :role :image :title accessible-name :source source :fit fit :region region :sampling sampling :w width :h height)
          :class class :stylesheet stylesheet :style style))
(defmethod l:measure-content ((node still) font width children)
  (declare (ignore font width children))
  (destructuring-bind (x y width height) (handler-case (still-part node 0) (error () (list 0 0 48 48))) (declare (ignore x y)) (values width height)))
(defun still-part (node time)
  (or (still-region node)
      (multiple-value-bind (width height) (p:picture-size (still-source node))
        (multiple-value-bind (count fps) (lisp-graphics/resource:frames (still-source node))
          (let ((each (/ width count))) (list (* each (mod (floor (* time fps)) count)) 0 each height))))))
(defmethod presentation:paint-content :around ((node still) app surface placed visible)
  (declare (ignore visible))
  (handler-case (call-next-method)
    (error ()
      (multiple-value-bind (x y w h) (l:content-box placed)
        (let ((ink (rt:ink app :warn)))
          (p:rect surface x y w h ink 0 1)
          (p:line surface x y (+ x w) (+ y h) ink) (p:line surface (+ x w) y x (+ y h) ink))))))
(defmethod presentation:paint-content ((node still) app surface placed visible)
  (declare (ignore visible))
  (multiple-value-bind (x y w h) (l:content-box placed)
    (let ((region (still-part node (if (rt::app-reduced-motion app) 0 (rt::app-clock app)))) (nearest (eq :nearest (still-sampling node))))
      (when (and (null (still-region node)) (< 1 (lisp-graphics/resource:frames (still-source node)))) (setf (rt::app-playing app) (rt:app-frame app)))
      (if (eq :fill (still-fit node)) (p:picture surface (still-source node) x y w h :region region :nearest nearest)
          (multiple-value-bind (iw ih) (values (third region) (fourth region))
            (let* ((scale (ecase (still-fit node) (:none 1) (:contain (min (/ w iw) (/ h ih))) (:cover (max (/ w iw) (/ h ih))))) (dw (* iw scale)) (dh (* ih scale)))
              (p:with-clip (surface x y w h)
                (p:picture surface (still-source node) (+ x (/ (- w dw) 2)) (+ y (/ (- h dh) 2)) dw dh :region region :nearest nearest))))))))

(defun send-input (host &rest events)
  "Drive a mounted view with ordered raw EVENTS and render pending changes."
  (core:drive (rt:app-scene host) :events events))

(defmacro with-view ((host component &key (width 640) (height 480)) &body body)
  "Mount COMPONENT on a headless HOST. Draw once, run BODY and always unmount."
  `(let ((,host (open-view ,component :width ,width :height ,height)))
     (unwind-protect (progn (send-input ,host) ,@body) (close-view ,host))))

(defun click (host id)
  "Press and release the center of visible control ID. Signal if it is absent."
  (let ((entry (or (rt:target host id) (error "No visible control ~S" id))))
    (multiple-value-bind (x y) (rt:center entry)
      (send-input host (list :down x y) (list :up x y)))))

(defun control-info (entry)
  "Return a detached summary of a placed control for inspection and accessibility."
  (let ((node (rt:entry-node entry)))
    (list :id (copy-seq (rt:id entry)) :role (rt:role entry)
          :bounds (copy-list (rt:bounds entry))
          :title (copy-seq (rt::control-title node)) :style (rt::control-style node))))
