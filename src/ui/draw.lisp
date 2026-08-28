(defpackage #:lge2/ui/draw
  (:use #:cl)
  (:local-nicknames (#:blob #:lge2/wire/blob)
                    (#:gl-layout #:lge2/gl/layout)
                    (#:glyph #:lge2/gl/text)
                    (#:place #:lge2/ui/layout)
                    (#:wid #:lge2/ui/widget)
                    (#:view #:lge2/wire/view))
  (:documentation "A laid-out tree as instance rows, and the draw lists they go
in.

THE CLIENT NEEDS NOTHING NEW TO DRAW A MENU, AND THAT IS THE RESULT THIS FILE
REPORTS. A laid-out widget tree is quads and text; a DRAWS frame already names a
pass, a mesh, an instance count, a declared layout and a blob of rows; and
lge2/gl/text already turns a string into rows against a unit quad. So a panel is
an instance row, a button is an instance row, a caption is one row a glyph, and
every one of them travels on a frame the browser has understood since before
there were widgets. Not one line of src/client changed to put a menu on screen.

TWO LAYOUTS AND ONE MESH. Boxes go out under UI-PANEL, which is a rectangle and
a colour and nothing else. Labels and images go out under the text rows layout
-- rectangle, atlas rectangle, colour -- because an image IS a glyph as far as a
vertex is concerned, and giving them separate descriptions of the same four
corners would be two things to keep in step. Both are drawn against the one unit
quad lge2/gl/text declares.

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
           #:pack #:frames-of #:empty-frame))
(in-package #:lge2/ui/draw)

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

(defun %rect (out p)
  (blob:f32-into out (place:placed-x p))
  (blob:f32-into out (place:placed-y p))
  (blob:f32-into out (place:placed-w p))
  (blob:f32-into out (place:placed-h p)))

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

(defun %label (b p f text-pass)
  (let ((lines (place:placed-lines p))
        (node (place:placed-node p)))
    (when lines
      (let ((pad (or (wid:widget-pad node) 0)))
        (multiple-value-bind (data count which)
            (glyph:text-rows f (%joined lines)
                             :at (list (+ (place:placed-x p) pad)
                                       (+ (place:placed-y p) pad))
                             :size (wid:label-size node)
                             :colour (or (wid:widget-fg node) +ink+))
          (%absorb (%into b text-pass which) data count))))))

(defun %image (b p)
  (let* ((node (place:placed-node p))
         (pass (or (wid:image-pass node)
                   (error "the image ~a names no pass. A pass is what binds ~
                           the texture it is a rectangle of, so there is ~
                           nowhere to draw it and nothing to draw it from"
                          (or (wid:widget-id node) "with no id"))))
         (region (or (wid:image-region node) '(0.0 0.0 1.0 1.0)))
         (e (%into b pass +rows-layout+)))
    (%rect (entry-data e) p)
    (dolist (u region) (blob:f32-into (entry-data e) u))
    (%tint (entry-data e) (or (wid:widget-fg node) +ink+))
    (incf (entry-count e))))

(defun pack (b p f &key (panel-pass "ui-panel") (text-pass "ui-text"))
  "Pack the laid-out tree P into the batch B, measured in the font F.

A widget with a BG contributes a panel quad whatever else it is, so a label with
a background behind it is one label and not a box wrapping one. Everything else
follows the tag."
  (place:walk p
              (lambda (each)
                (let* ((node (place:placed-node each))
                       (tag (wid:node-tag node))
                       (bg (wid:widget-bg node)))
                  (when bg (%panel b each bg panel-pass))
                  (cond ((string= tag "label") (%label b each f text-pass))
                        ((string= tag "image") (%image b each))))))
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
