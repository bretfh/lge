(defpackage #:lisp-graphics/ui
  (:use #:cl)
  (:documentation "Subclass COMPONENT and specialize VIEW and HANDLE-ACTION.
Compose controls with ROW and COLUMN. IDs are unique across the visible tree.
Use WITH-VIEW to exercise the same input routing without a window.")
  (:local-nicknames (#:rt #:lisp-graphics/ui/runtime)
                    (#:core #:lisp-graphics/core)
                    (#:widget #:lisp-graphics/ui/widget))
  (:import-from #:lisp-graphics/ui/events #:event #:event-id #:event-value #:event-subject #:make-event)
  (:import-from #:lisp-graphics/core #:attach #:detach #:invalidate)
  (:import-from #:lisp-graphics/ui/runtime #:embed)
  (:export #:component #:view #:handle-action #:event #:event-id #:event-value #:event-subject
           #:row #:column #:label #:button #:text-field #:attach #:detach #:embed #:invalidate
           #:with-view #:send-input #:click #:control-info))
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
  (handle-action self verb event))

(defun label (text &key (height 24) width (style :caption) foreground)
  "Display TEXT without handling input. Sizes are logical pixels."
  (rt:caption text :h height :w width :style style :fg foreground))

(defun button (label &key id on-activate value subject disabled
                          (height 34) width (style :button))
  "Create a button with string ID. Click, Enter or Space sends ON-ACTIVATE
to its owner with VALUE and SUBJECT. Disabled controls ignore activation."
  (check-type id string)
  (check-type on-activate (and keyword (not null)))
  (rt:button id label on-activate :arg (make-event id subject value)
             :disabled disabled :h height :w width :style style))

(defun text-field (text &key id on-commit subject (height 34) width)
  "Edit a string. Enter sends ON-COMMIT with the new text and original SUBJECT.
Escape cancels. Convert units or numbers in the handler."
  (check-type id string)
  (check-type text string)
  (check-type on-commit (and keyword (not null)))
  (rt:field id text on-commit :arg (make-event id subject nil) :h height :w width))

(defun row (children &key (gap 0) (padding 0) (width :grow) height background
                          (align :stretch) (justify :start))
  "Lay out CHILDREN left to right, skipping NIL. GAP and PADDING are logical
pixels. Use :GROW for WIDTH or HEIGHT to share the available space."
  (widget:box :dir :row :children (remove nil children) :gap gap :pad padding
              :w width :h height :bg background :align align :justify justify))

(defun column (children &key (gap 0) (padding 0) (width :grow) height background
                             (align :stretch) (justify :start))
  "Lay out CHILDREN top to bottom, skipping NIL. GAP and PADDING are logical
pixels. Use :GROW for WIDTH or HEIGHT to share the available space."
  (widget:box :dir :column :children (remove nil children) :gap gap :pad padding
              :w width :h height :bg background :align align :justify justify))

(defun send-input (host &rest events)
  "Drive a mounted view with ordered raw EVENTS and render pending changes."
  (core:drive (rt:app-scene host) :events events))

(defmacro with-view ((host component &key (width 640) (height 480)) &body body)
  "Mount COMPONENT on a headless HOST. Draw once, run BODY and always unmount."
  (let ((root (gensym "ROOT")))
    `(let* ((,root ,component)
            (,host (rt:make-app :scene ,root :width ,width :height ,height)))
       (core:mount ,root ,host)
       (unwind-protect
            (progn (send-input ,host) ,@body)
         (core:unmount ,root)))))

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
