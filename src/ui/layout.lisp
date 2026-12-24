(defpackage #:lisp-graphics/ui/layout
  (:use #:cl)
  (:local-nicknames (#:font #:lisp-graphics/ui/metrics)
                    (#:wid #:lisp-graphics/ui/widget))
  (:documentation "A tree of widgets resolved to absolute rectangles, and the
hit test that reads them back.

THE ENGINE LAYS IT OUT BECAUSE THERE IS NO BROWSER TO DEFER TO, and because the
font metrics are already in this image. FONT:MEASURE and FONT:WRAP are exactly
what a layout pass wants and exactly what ~/git/cl/lge could not have: it picks
widths like :w (px 20) by eye, because a server cannot measure DOM text and has
to guess at what the other image will do with it. Nothing here guesses. A
label's width is the sum of its advances and a wrapped line is a decision this
image makes before a byte is packed.

A BOX MODEL AND NOT FLEXBOX. Two passes. MEASURE runs bottom up and answers what
each widget wants: a label wants its text, a box wants its children stacked
along its direction with its gaps and its padding, and a widget with a fixed W
or H wants that. PLACE runs top down and hands out the space that exists: along
the main axis the leftover after the naturals and the gaps is shared between the
children that asked to :GROW, and if none did, JUSTIFY decides where the block
sits; across it, a number is a number, :GROW is the whole cross size, :STRETCH
on the parent is the same, and otherwise ALIGN places the natural size in the
room available. That is the whole model.

WHOLE PIXELS EVERYWHERE. Every division rounds down and every measured text size
rounds up, because the pass that draws this magnifies its target with NEAREST
and a glyph landing on half a pixel is the blurry caption lisp-graphics/gl/font's notes
are about. A layout that were exact and fractional would be a legibility bug
that only appears at certain window sizes.

AVAIL IS OFFERED DOWNWARD AND IS AN UPPER BOUND, NOT A PROMISE. A wrapping label
breaks to its own W if it has one and otherwise to the content width its parent
was working in. In a row of several children that is more room than the label
will actually get, which is the one place this model is looser than flexbox: the
alternative is measuring twice, and a menu does not need it. Give a wrapping
label a W and the question does not arise.

WALK-VISIBLE intersects every child with its parent. Drawing and input see
the same half-open rectangles, even when a child exceeds its allocation.")
  (:export #:placed #:placedp #:placed-node #:placed-x #:placed-y #:placed-w
           #:placed-h #:placed-children #:placed-lines
           #:arrange #:hit #:walk #:insidep #:measure-content #:arrange-children #:takes-input-p
           #:place-child #:walk-visible #:rectangle #:intersection-of #:contains-point-p
           #:paint #:deliver
           #:+directions+ #:+aligns+ #:+justifies+ #:+pointers+))
(in-package #:lisp-graphics/ui/layout)

(defparameter +directions+ '(:row :column)
  "How a box stacks what is inside it. :COLUMN by default, because a menu is a
column of things and the commonest case should be the one nobody writes down.")

(defparameter +aligns+ '(:start :center :end :stretch)
  "Where a child sits across the box's direction. :STRETCH makes every child as
wide as the content box, which is what a column of full-width buttons is.")

(defparameter +justifies+ '(:start :center :end)
  "Where the children sit along the box's direction, when there is room left
over and nobody asked to grow.")

(defparameter +pointers+ '(:none :take)
  "Whether a widget may be found by a hit test. NIL and :TAKE both take the
pointer; :NONE declines it.")

(defstruct (placed (:constructor %placed (node children lines)))
  "One widget with a rectangle: the node it came from, where it landed, what is
inside it, and, for a label, the lines the wrap decided on.

LINES IS KEPT SO THE DRAWING SIDE NEVER WRAPS. Wrapping twice is two chances to
disagree about where a break went, and the second one would be the one on
screen."
  node
  (x 0) (y 0) (w 0) (h 0)
  (children '())
  (lines '()))

(defun placedp (x)
  "Whether X is a laid-out node. DEFSTRUCT calls this PLACED-P and the package
promised PLACEDP, which is the spelling the rest of this tree uses."
  (placed-p x))

(defun %one-of (value choices node what)
  (unless (or (null value) (member value choices))
    (error "widget ~a is ~s and ~a is one of ~{~s~^ ~}"
           (or (wid:widget-id node) (wid:node-tag node)) value what choices))
  value)

(defun %dir (node)
  (or (%one-of (wid:widget-dir node) +directions+ node "a direction") :column))

(defun %align (node)
  (or (%one-of (wid:widget-align node) +aligns+ node "an alignment") :start))

(defun %justify (node)
  (or (%one-of (wid:widget-justify node) +justifies+ node "a justification")
      :start))

(defun takes-input-p (node)
  (not (eq :none (%one-of (wid:widget-pointer node) +pointers+ node
                          "a pointer state"))))

(defun %gap (node) (or (wid:widget-gap node) 0))

(defun %pad (node) (or (wid:widget-pad node) 0))

(defun %size (value)
  (and (numberp value) value))

(defun %growp-value (value)
  (eq :grow value))

(defun %font (f node)
  (or f
      (error "the label ~a has to be measured and ARRANGE was given no font. ~
              A label's size is the sum of its advances and there is nothing ~
              to sum without one"
             (or (wid:widget-id node) "with no id"))))

(defun %split (string)
  (let ((out '()) (start 0))
    (dotimes (i (length string) (nreverse (cons (subseq string start) out)))
      (when (char= #\Newline (char string i))
        (push (subseq string start i) out)
        (setf start (1+ i))))))

(defun %lines (node f width)
  (let ((text (or (wid:label-text node) "")))
    (if (wid:label-wrap node)
        (font:wrap f text width :size (wid:label-size node))
        (%split text))))

(defun %text-size (f lines size)
  (let ((wide 0))
    (dolist (line lines)
      (setf wide (max wide (ceiling (font:measure f line :size size)))))
    (values wide
            (ceiling (* (length lines) (or size (font:line-height f)))))))

(defun %content (node kids)
  (let ((gap (%gap node))
        (rowp (eq :row (%dir node)))
        (wide 0)
        (high 0))
    (dolist (k kids)
      (if rowp
          (setf wide (+ wide (placed-w k)) high (max high (placed-h k)))
          (setf wide (max wide (placed-w k)) high (+ high (placed-h k)))))
    (when (cdr kids)
      (let ((total (* gap (1- (length kids)))))
        (if rowp (incf wide total) (incf high total))))
    (values wide high)))

(defgeneric measure-content (node font width children)
  (:documentation "Return the natural content width, height and optional text lines."))
(defmethod measure-content ((node wid:node) font width children)
  (declare (ignore font width))
  (%content node children))
(defmethod measure-content ((node wid:label) font width children)
  (declare (ignore children))
  (let* ((f (%font font node)) (lines (%lines node f width)))
    (multiple-value-bind (w h) (%text-size f lines (wid:label-size node))
      (values w h lines))))

(defun %measure (node f avail)
  "What NODE wants, bottom up, offered AVAIL pixels of content width."
  (let* ((pad (%pad node))
         (fixed-w (%size (wid:widget-w node)))
         (inner (max 0 (- (or fixed-w avail) (* 2 pad))))
         (kids (mapcar (lambda (k) (%measure k f inner)) (wid:node-children node))))
    (multiple-value-bind (wide high lines) (measure-content node f inner kids)
      (let ((p (%placed node kids lines)))
        (setf (placed-w p) (or fixed-w (+ wide (* 2 pad)))
              (placed-h p) (or (%size (wid:widget-h node)) (+ high (* 2 pad))))
        p))))

(defun %main (p rowp)
  (if rowp (placed-w p) (placed-h p)))

(defun %growp (p rowp)
  (%growp-value (if rowp
                    (wid:widget-w (placed-node p))
                    (wid:widget-h (placed-node p)))))

(defun %cross (p rowp room align)
  (let ((value (if rowp
                   (wid:widget-h (placed-node p))
                   (wid:widget-w (placed-node p)))))
    (cond ((numberp value) value)
          ((%growp-value value) room)
          ((eq align :stretch) room)
          (t (if rowp (placed-h p) (placed-w p))))))

(defun %offset (mode slack)
  (let ((room (max 0 slack)))
    (cond ((eq mode :center) (floor room 2))
          ((eq mode :end) room)
          (t 0))))

(defgeneric arrange-children (node placed x y width height))
(defun place-child (p x y w h)
  (setf (placed-x p) x (placed-y p) y (placed-w p) w (placed-h p) h)
  (arrange-children (placed-node p) p x y w h)
  p)
(defmethod arrange-children ((node wid:node) p x y w h)
  (let ((kids (placed-children p)))
    (when kids
      (let* ((pad (%pad node))
             (gap (%gap node))
             (rowp (eq :row (%dir node)))
             (align (%align node))
             (cx (+ x pad))
             (cy (+ y pad))
             (cw (max 0 (- w (* 2 pad))))
             (ch (max 0 (- h (* 2 pad))))
             (main (if rowp cw ch))
             (room (if rowp ch cw))
             (spent (+ (* gap (1- (length kids)))
                       (loop :for k :in kids :sum (%main k rowp))))
             (growers (count-if (lambda (k) (%growp k rowp)) kids))
             (share (if (plusp growers)
                        (floor (max 0 (- main spent)) growers)
                        0))
             (at (if (plusp growers) 0 (%offset (%justify node) (- main spent)))))
        (dolist (k kids)
          (let* ((along (+ (%main k rowp) (if (%growp k rowp) share 0)))
                 (across (%cross k rowp room align))
                 (off (%offset (if (eq align :stretch) :start align)
                               (- room across))))
            (if rowp
                (place-child k (+ cx at) (+ cy off) along across)
                (place-child k (+ cx off) (+ cy at) across along))
            (setf at (+ at along gap)))))))
  p)

(defun arrange (node &key font (x 0) (y 0) (width 0) (height 0))
  "NODE as a tree of absolute rectangles in target pixels, rooted at X Y.

WIDTH and HEIGHT are the room the root is offered, which is what :GROW on the
root resolves to and what a wrapping label at the top of the tree breaks
against. A root with a fixed W or H takes it, and a root with neither is its own
natural size, so a menu can be laid out on its own without inventing a viewport
for it.

FONT is what labels are measured with, and there is deliberately no default: a
tree with a label in it and no font is an error naming the label rather than a
tree that lays out to nothing and draws as nothing."
  (let ((p (%measure node font width)))
    (place-child p x y
            (if (%growp-value (wid:widget-w node)) width (placed-w p))
            (if (%growp-value (wid:widget-h node)) height (placed-h p)))))

(defun insidep (p x y)
  "Whether X Y is in P's rectangle, taking the top and left edges and not the
bottom and right. Half open, so two boxes that touch never both answer for the
pixel between them."
  (and (<= (placed-x p) x) (< x (+ (placed-x p) (placed-w p)))
       (<= (placed-y p) y) (< y (+ (placed-y p) (placed-h p)))))

(defun rectangle (p)
  (list (placed-x p) (placed-y p) (placed-w p) (placed-h p)))
(defun intersection-of (a b)
  (destructuring-bind (x y w h) a
    (destructuring-bind (u v i j) b
      (let ((l (max x u)) (top (max y v)) (r (min (+ x w) (+ u i))) (bot (min (+ y h) (+ v j))))
        (when (and (< l r) (< top bot)) (list l top (- r l) (- bot top)))))))
(defun contains-point-p (rect x y)
  (destructuring-bind (a b w h) rect (and (<= a x) (< x (+ a w)) (<= b y) (< y (+ b h)))))

(defun walk-visible (placed visit &optional (clip (rectangle placed)) parent)
  "Visit in paint order. VISIT receives placement, clipped bounds and parent,
and returns the parent value to pass to children."
  (let ((visible (intersection-of (rectangle placed) clip)))
    (when visible
      (let ((next (funcall visit placed visible parent)))
        (dolist (child (placed-children placed))
          (walk-visible child visit visible next))))))

(defgeneric paint (node backend placed bounds)
  (:documentation "Emit a widget into BACKEND. BOUNDS is the visible part of PLACED."))
(defgeneric deliver (node scene placed event)
  (:documentation "Return true when the widget consumes a normalized input event.")
  (:method ((node wid:node) scene placed event)
    (declare (ignore scene placed event)) nil))

(defun hit (p x y)
  "The widget under X Y that names a message, or NIL.

SERVER-SIDE, AGAINST THE RECTANGLES THIS FILE COMPUTED, AND IT COSTS A ROUND
TRIP. The browser sends where it was pressed and learns nothing about what is
under the pointer, so there is no hover, no pressed state and no visual feedback
until the answer comes back and the next frame's draw list carries it. On a
local socket that is a frame or two and nobody sees it; over a real network it
is the latency, once per press. It is bought deliberately: the alternative is
the tree on the client, which is the client knowing what it is drawing, and the
rule this engine keeps is that it does not.

DEEPEST FIRST AND LAST SIBLING FIRST, so a button on top of a panel wins over
the panel and a later child wins over an earlier one, which is the order they
were drawn in. A widget with no ON is never answered and never blocks: a press
on an inert label inside a button finds the button, which is what makes a button
with a caption in it one thing rather than a hole."
  (let ((found nil))
    (walk-visible p (lambda (placed bounds parent)
                      (declare (ignore parent))
                      (let ((node (placed-node placed)))
                        (when (and (wid:widget-on node) (takes-input-p node)
                                   (contains-point-p bounds x y))
                          (setf found placed)))))
    found))

(defun walk (p function)
  "Call FUNCTION on P and everything under it, parents before children, which is
the order they have to be drawn in."
  (funcall function p)
  (dolist (k (placed-children p)) (walk k function))
  p)
