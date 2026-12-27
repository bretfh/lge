(defpackage #:lisp-graphics/ui/draw
  (:use #:cl)
  (:local-nicknames (#:blob #:lisp-graphics/wire/blob)
                    (#:gl-layout #:lisp-graphics/gl/layout)
                    (#:glyph #:lisp-graphics/gl/text)
                    (#:place #:lisp-graphics/ui/layout)
                    (#:wid #:lisp-graphics/ui/widget)
                    (#:view #:lisp-graphics/wire/view))
  (:documentation "A laid-out tree as instance rows, and the draw lists they go
in.

THE CLIENT NEEDS NOTHING NEW TO DRAW A MENU, AND THAT IS THE RESULT THIS FILE
REPORTS. A laid-out widget tree is quads and text; a DRAWS frame already names a
pass, a mesh, an instance count, a declared layout and a blob of rows; and
lisp-graphics/gl/text already turns a string into rows against a unit quad. So a panel is
an instance row, a button is an instance row, a caption is one row a glyph, and
every one of them travels on a frame the browser has understood since before
there were widgets. Not one line of src/client changed to put a menu on screen.

TWO LAYOUTS AND ONE MESH. Boxes go out under UI-PANEL, which is a rectangle and
a colour and nothing else. Labels and images go out under the text rows layout
-- rectangle, atlas rectangle, colour -- because an image IS a glyph as far as a
vertex is concerned, and giving them separate descriptions of the same four
corners would be two things to keep in step. Both are drawn against the one unit
quad lisp-graphics/gl/text declares.

A DRAWS FRAME IS KEYED BY PASS AND MESH ON THE CLIENT AND REPLACES WHAT WAS
THERE. Every widget primitive shares one mesh, so two frames for one pass would
be the second erasing the first: what looked like a panel with no buttons on it,
or buttons with no panel under them, depending which arrived last. That is why a
BATCH exists at all. Everything being drawn is packed into one batch and the
frames come out of it, one per pass, whatever the tree looked like and however
many trees there were.

AN IMAGE NAMES ITS OWN PASS AND A BOX AND A LABEL DO NOT. A pass is what binds a
texture, so the picture a widget shows is the pass it is drawn in, and only the
tree knows which picture this is. Boxes and labels have one answer each -- flat
colour, and the font atlas -- so they take theirs from the call. A texture prop
would have meant a second list somewhere pairing textures with passes.")
  (:export #:+panel-layout+ #:+rows-layout+ #:+quad-mesh+ #:declare-ui
           #:batch #:batchp #:batch-entries
           #:entry #:entry-pass #:entry-layout #:entry-count
           #:atlas-backend #:make-atlas-backend #:atlas-backend-batch #:pack #:frames-of #:empty-frame))
(in-package #:lisp-graphics/ui/draw)

(defparameter +panel-layout+ "ui-panel"
  "A rectangle in target pixels and a colour: what a box is.")

(defparameter +rows-layout+ glyph:+rows-layout+
  "What a label and an image are, which is what a glyph is.")

(defparameter +quad-mesh+ glyph:+quad-mesh+)

(defparameter +ink+ '(1.0 1.0 1.0 1.0)
  "What a widget draws in when it named no FG. White, because a tint multiplies
and white is the tint that changes nothing.")

(defun declare-ui ()
  "Declare the layouts and the mesh a widget tree is drawn with.

Idempotent, and safe to call from a game's SETUP beside its own declarations.
It calls GLYPH:DECLARE-TEXT, so a game that draws widgets does not also have to
remember to declare text: a label is text and there is no arrangement in which
one is wanted without the other."
  (glyph:declare-text)
  (gl-layout:layout +panel-layout+
                    '(rect 4 :f32)
                    '(tint 4 :u8 :normalise t))
  +panel-layout+)

(defstruct (entry (:constructor %entry (pass layout data)))
  "The rows destined for one pass under one layout, and how many there are."
  (pass "" :type string)
  (layout "" :type string)
  data
  (count 0))

(defstruct (batch (:constructor batch ()))
  "Everything being drawn this frame, grouped by the pass that draws it."
  (entries '()))

(defun batchp (x)
  "Whether X is a draw batch. DEFSTRUCT calls this BATCH-P and the package
promised BATCHP."
  (batch-p x))

(defun %buffer ()
  (make-array 0 :element-type '(unsigned-byte 8) :adjustable t :fill-pointer 0))

(defun %into (b pass layout)
  (or (find-if (lambda (e)
                 (and (string= pass (entry-pass e))
                      (string= layout (entry-layout e))))
               (batch-entries b))
      (let ((e (%entry pass layout (%buffer))))
        (setf (batch-entries b) (append (batch-entries b) (list e)))
        e)))

(defun %tint (out colour)
  (dotimes (i 4)
    (vector-push-extend (min 255 (max 0 (round (* 255 (elt colour i))))) out)))

(defun %rect (out bounds)
  (dolist (value bounds) (blob:f32-into out value)))

(defun %panel (b p colour panel-pass)
  (let ((e (%into b panel-pass +panel-layout+)))
    (%rect (entry-data e) p)
    (%tint (entry-data e) colour)
    (incf (entry-count e))))

(defun %joined (lines)
  (format nil "~{~a~^~%~}" lines))

(defun %absorb (e data count)
  (loop :for byte :across data :do (vector-push-extend byte (entry-data e)))
  (incf (entry-count e) count))

(defun %label (b p f text-pass clip colour)
  (let ((lines (place:placed-lines p))
        (node (place:placed-node p)))
    (when lines
      (let ((pad (or (wid:widget-pad node) 0)))
        (multiple-value-bind (data count which)
            (glyph:text-rows f (%joined lines)
                             :at (list (+ (place:placed-x p) pad)
                                       (+ (place:placed-y p) pad))
                             :size (wid:label-size node) :clip clip
                             :colour colour)
          (%absorb (%into b text-pass which) data count))))))

(defun %image (b p bounds colour)
  (let* ((node (place:placed-node p))
         (pass (or (wid:image-pass node)
                   (error "the image ~a names no pass. A pass is what binds ~
                           the texture it is a rectangle of, so there is ~
                           nowhere to draw it and nothing to draw it from"
                          (or (wid:widget-id node) "with no id"))))
         (region (or (wid:image-region node) '(0.0 0.0 1.0 1.0)))
         (e (%into b pass +rows-layout+)))
    (%rect (entry-data e) bounds)
    (destructuring-bind (u v s t1) (coerce region 'list)
      (destructuring-bind (x y w h) bounds
        (let ((left (- x (place:placed-x p))) (top (- y (place:placed-y p)))
              (du (/ (- s u) (place:placed-w p))) (dv (/ (- t1 v) (place:placed-h p))))
          (dolist (value (list (+ u (* left du)) (+ v (* top dv))
                               (+ u (* (+ left w) du)) (+ v (* (+ top h) dv))))
            (blob:f32-into (entry-data e) value)))))
    (%tint (entry-data e) colour)
    (incf (entry-count e))))

(defstruct atlas-backend (batch (batch)) font (panel "ui-panel") (text "ui-text") host)
(defun rgba (out colour)
  (if (typep colour 'sequence) colour
      (let ((rgb (lisp-graphics/ui/runtime:ink (atlas-backend-host out) colour)))
        (list (/ (ldb (byte 8 16) rgb) 255.0)
              (/ (ldb (byte 8 8) rgb) 255.0)
              (/ (ldb (byte 8 0) rgb) 255.0) 1.0))))
(defmethod place:paint :before ((node wid:node) (out atlas-backend) placed bounds)
  (when (wid:widget-bg node)
    (%panel (atlas-backend-batch out) bounds (rgba out (wid:widget-bg node)) (atlas-backend-panel out))))
(defmethod place:paint ((node wid:node) (out atlas-backend) placed bounds) nil)
(defmethod place:paint ((node wid:label) (out atlas-backend) placed bounds)
  (%label (atlas-backend-batch out) placed (atlas-backend-font out) (atlas-backend-text out)
          bounds (rgba out (or (wid:widget-fg node) +ink+))))
(defmethod place:paint ((node wid:image) (out atlas-backend) placed bounds)
  (%image (atlas-backend-batch out) placed bounds (rgba out (or (wid:widget-fg node) +ink+))))

(defmethod place:paint ((node lisp-graphics/ui/runtime:control) (out atlas-backend) placed bounds)
  (let* ((app (atlas-backend-host out))
         (item lisp-graphics/ui/presentation:*painting*)
         (id (wid:widget-id node))
         (field (eq (lisp-graphics/ui/runtime:role item) :field))
         (active (and id (equal id (lisp-graphics/ui/runtime:app-focus app))))
         (title (if (and active field) (lisp-graphics/ui/runtime::app-editing app) (lisp-graphics/ui/runtime::control-title node)))
         (batch (atlas-backend-batch out)))
    (when (eq (lisp-graphics/ui/runtime:role item) :picture)
      (lisp-graphics/ui::map-picture
       node (place:rectangle placed) bounds
       (lambda (x y w h rgb alpha)
         (%panel batch (list x y w h) (append (subseq (rgba out rgb) 0 3) (list (float alpha))) (atlas-backend-panel out)))))
    (when (or field (eq (lisp-graphics/ui/runtime:role item) :button))
      (%panel batch bounds (rgba out (cond ((and id (equal id (lisp-graphics/ui/runtime:app-active app))) :press)
                                          ((and id (equal id (lisp-graphics/ui/runtime:app-hover app))) :hover)
                                          (active :accent-bg) (field :base) (t :raised)))
              (atlas-backend-panel out)))
    (when (and title (plusp (length title)))
      (multiple-value-bind (data count layout)
          (glyph:text-rows (atlas-backend-font out) title :clip bounds
                           :at (list (+ 4 (place:placed-x placed)) (place:placed-y placed))
                           :colour (rgba out (or (wid:widget-fg node) :text)))
        (%absorb (%into batch (atlas-backend-text out) layout) data count)))))

(defun pack (b p f &key (panel-pass "ui-panel") (text-pass "ui-text"))
  "Pack the laid-out tree P into the batch B, measured in the font F.

A widget with a BG contributes a panel quad whatever else it is, so a label with
a background behind it is one label and not a box wrapping one. Everything else
dispatches on the widget and backend classes."
  (let* ((out (make-atlas-backend :batch b :font f :panel panel-pass :text text-pass))
         (app (lisp-graphics/ui/runtime:make-app :backend out)))
    (setf (atlas-backend-host out) app (lisp-graphics/ui/runtime:app-surface app) f)
    (lisp-graphics/ui/runtime:paint-tree app p (place:rectangle p) nil))
  b)

(defun frames-of (b &optional (mesh +quad-mesh+))
  "The batch as DRAWS frames, one per pass."
  (loop :for e :in (batch-entries b)
        :collect (view:draws :pass (entry-pass e)
                             :mesh mesh
                             :instances (entry-count e)
                             :layout (entry-layout e)
                             :data (coerce (entry-data e)
                                           '(simple-array (unsigned-byte 8) (*))))))

(defun empty-frame (pass layout &optional (mesh +quad-mesh+))
  "A draw list of nothing, for a pass that had rows and has none now.

The wire has no mark for a pass going away: a client keyed by pass and mesh goes
on drawing the last rows it was given forever. A menu that was dismissed would
stay on the screen, which is the one failure a player would call a ghost and an
author would never see in a test."
  (view:draws :pass pass :mesh mesh :instances 0 :layout layout
              :data (make-array 0 :element-type '(unsigned-byte 8))))
