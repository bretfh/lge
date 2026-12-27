(in-package #:lisp-graphics/ui)

(defmethod lisp-graphics/app:root ((host rt:application))
  (if (lisp-graphics/app/context:context-session host) (call-next-method) (rt:app-scene host)))

(defun host (component)
  "The host showing COMPONENT to the person using it now. The calls below take either one."
  (rt:viewer-context component))
(defun owner (target) (if (typep target 'rt:application) (rt:app-scene target) target))

(defun dialog (target view &key id (width 480) (height 160) x y)
  "Show VIEW over everything else, in the middle or at X Y. VIEW is a widget, or a function called for each drawing.
It takes the style of TARGET, which gets the messages its controls send. Escape or a press outside closes it."
  (rt:dialog (host target) (or id "dialog") (lambda (host) (declare (ignore host)) (if (functionp view) (funcall view) view)) width height x y (owner target)))
(defun close-dialog (target)
  "Close the dialog or menu that is open."
  (rt:dialog (host target) nil nil 0 0))
(defun dialog-open-p (target)
  "Is a dialog or menu open?"
  (and (rt:app-overlay (host target)) t))

(defun focus (target id)
  "Give the keyboard to visible control ID, or take it away with NIL."
  (rt:focus (host target) (rt:target (host target) id)))
(defun focused (target)
  "The ID of the control with the keyboard."
  (rt:app-focus (host target)))
(defun clipboard (target)
  "The text on the clipboard. It can be set."
  (rt:clipboard (rt:app-backend (host target))))
(defun (setf clipboard) (text target) (setf (rt:clipboard (rt:app-backend (host target))) text))
(defun hovered (target)
  "The ID of the control under the pointer, including while dragging."
  (rt:app-hover (host target)))
(defun pressed (target)
  "The ID of the control the pointer went down on, until it is let go."
  (rt:app-active (host target)))
(defun pointer (target)
  "Where the pointer is, as two values."
  (values (rt:app-mx (host target)) (rt:app-my (host target))))
(defun modifiers (target)
  "The modifier keys held down, from :SHIFT, :CONTROL and :ALT."
  (loop for (mask name) in '((#x3 :shift) (#xcc0 :control) (#x300 :alt)) when (logtest mask (rt:app-mods (host target))) collect name))
(defun bounds (target id)
  "Where visible control ID is, as (X Y WIDTH HEIGHT), or NIL."
  (let ((entry (rt:target (host target) id))) (when entry (copy-list (rt:bounds entry)))))
(defun size (target)
  "The width and height of the window in logical pixels."
  (values (rt:app-width (host target)) (rt:app-height (host target))))
(defun quit (target)
  "Close the window without asking."
  (setf (rt:app-quit (host target)) t))
(defun quit-p (target)
  "Has the window been told to close?"
  (rt:app-quit (host target)))

(defun editing (target)
  "The text in the field being typed in, before Enter commits it."
  (copy-seq (rt::app-editing (host target))))
(defun scroll-to (target id where)
  "Scroll control ID to WHERE pixels from its start, or to its :END."
  (setf (gethash id (rt::app-scrolls (host target))) (if (eq :end where) most-positive-fixnum where)))
(defun control-at (target x y)
  "Two values for the control at X Y: its ID, and the component that made it."
  (let ((entry (rt:inspect-at (host target) x y))) (when entry (values (rt:id entry) (rt:entry-scene entry)))))

(defun highlight (target bounds)
  "Outline the rectangle returned by BOUNDS on each native frame. NIL removes the outline. Return the previous inspector."
  (let* ((app (host target)) (previous (rt:app-inspect app)))
    (setf (rt:app-inspect app) bounds)
    (rt:invalidate app)
    previous))

(defvar *decorating* nil)
(defgeneric decorate (component)
  (:documentation "Draw on PAINT:*SURFACE* over the whole window, above any 3D view. Return true if something was drawn. Only the root is asked.")
  (:method ((component component)) nil))
(defmethod rt:decorated-p ((self component) host)
  (declare (ignore host))
  (rest (compute-applicable-methods #'decorate (list self))))
(defmethod rt:decorate ((self component) host)
  (let ((p:*surface* (rt:app-surface host)) (*decorating* host) (presentation:*painting* nil)
        (rt::*variables* (outer-variables host)))
    (decorate self)))
(defun outer-variables (host)
  (let ((top (presentation::view-of host (rt:app-scene host)))) (when top (lisp-graphics/ui/style:variables-of top))))

(defun painter () (or *decorating* (rt:viewer-context (rt:entry-scene presentation:*painting*))))
(defun ink (color &optional target)
  "The color to paint with for COLOR, such as :ACCENT, in the widget being drawn. A stylesheet sets it with :--ACCENT.
Give a TARGET to ask outside a drawing."
  (if target (let* ((host (host target)) (rt::*variables* (outer-variables host))) (rt:ink host color))
      (rt:ink (painter) color)))
(defun content-box (placed)
  "Four values: where the inside of a placed widget starts, and its size."
  (l:content-box placed))
(defun placed-widget (placed)
  "Return the widget associated with a placement supplied to PAINT-VIEW."
  (l:placed-node placed))
(defun inside-rectangle-p (rectangle x y)
  "Test a point against (LEFT TOP WIDTH HEIGHT), excluding the far edges."
  (l:contains-point-p rectangle x y))
(defun grid-tracks (placed)
  "Read the resolved grid as (COLUMNS ROWS COLUMN-GAP ROW-GAP), or NIL.
The other two values are the authored column and row specifications."
  (when (l:placed-tracks placed)
    (let ((style (l:placed-values placed)))
      (values (copy-tree (l:placed-tracks placed))
              (copy-tree (style:value style :grid-template-columns))
              (copy-tree (style:value style :grid-template-rows))))))
(defun text-baselines (surface placed visible)
  "Return the visible text spans of a painted widget as lists of X, baseline Y and width."
  (let ((l:*font* surface))
    (when (l:placed-lines placed)
      (multiple-value-bind (x y width height step) (presentation::words-box placed)
        (declare (ignore height))
        (let* ((v (l:placed-values placed))
               (size (style:value v :font-size))
               (face (l:typeface v))
               (natural (nth-value 1 (p:extent surface "Mg" size face))))
          (destructuring-bind (u top w h) visible
            (loop for line in (l:placed-lines placed)
                  for text = (presentation:clipped-text surface line v width)
                  for slack = (max 0 (- width (l:text-width surface text v)))
                  for start = (+ x (case (style:value v :text-align)
                                    (:center (floor slack 2)) (:right slack) (t 0)))
                  for left = (max u start) for right = (min (+ u w) (+ start (- width slack)))
                  for line-top from (+ y (floor (- step natural) 2)) by step
                  for baseline = (round (+ line-top (p:baseline-offset surface text size face)))
                  when (and (< left right) (<= top baseline) (< baseline (+ top h)))
                    collect (list left baseline (- right left)))))))))
(defun paint-view (tree x y width height &key states inspect)
  "Draw TREE as a window of its own would show it, with nothing in it to press. Return (WIDGET VISIBLE WHOLE) for each widget, back to front,
where VISIBLE and WHOLE are (X Y WIDTH HEIGHT). INSPECT, if provided, receives each
placed widget and its visible rectangle after painting. STATES answers the states to show for a widget's name, such as (\"hover\")."
  (let* ((app (painter)) (controls (rt:app-controls app)) (focus (rt:app-focus app)) (lisp-graphics/ui/style:*preview* (or states lisp-graphics/ui/style:*preview*)) (placed nil) (all nil))
    (unwind-protect
         (let ((rt::*variables* nil))
           (setf (rt:app-controls app) nil (rt:app-focus app) nil)
           (p:rect (rt:app-surface app) x y width height (rt:ink app :base))
                    (setf placed (rt:compose-tree app tree x y width height)))
      (setf (rt:app-controls app) controls (rt:app-focus app) focus))
    (l:walk-visible placed (lambda (p visible owner) (declare (ignore owner)) (when inspect (funcall inspect p visible)) (push (list (l:placed-node p) visible (l:rectangle p)) all) nil) (list x y width height))
    (nreverse all)))
(defun place-control (control x y width height)
  "While drawing, let CONTROL be pressed or dragged inside this rectangle. It is not drawn."
  (let ((app (painter)) (area (list x y width height)))
    (push (rt::entry control area area nil nil (rt:entry-scene presentation:*painting*)) (rt:app-controls app))
    control))

(defun open-view (component &key (width 640) (height 480))
  "Mount COMPONENT without a window and return its host. CLOSE-VIEW ends it."
  (let ((host (rt:make-app :scene component :width width :height height))) (core:mount component host) host))
(defun close-view (host)
  "Unmount what OPEN-VIEW mounted."
  (core:unmount (rt:app-scene host)))
