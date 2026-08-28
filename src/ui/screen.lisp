(defpackage #:lge2/ui/screen
  (:use #:cl)
  (:local-nicknames (#:d #:lge2/data)
                    (#:registry #:lge2/gl/registry)
                    (#:draw #:lge2/ui/draw)
                    (#:place #:lge2/ui/layout)
                    (#:wid #:lge2/ui/widget))
  (:documentation "A named widget tree, declared like anything else this engine
draws.

A SCREEN IS A DECLARATION AND NOT A CALL. It goes in a registry, it announces
itself, and lge2/game/serve resends it: redeclare a menu at a live REPL and the
browser has the new one on the next frame, exactly as with a mesh or a texture
or a shader. That is the whole spine of this engine and a UI that sat outside it
would be the one part of a live image that was not live.

THE LAYOUT RUNS AT DECLARATION AND NOT PER TICK. A menu changes when something
about it changes, which is when a button was pressed or a value moved, and both
of those are a redeclaration. Laying out a static tree sixty times a second to
get the same rectangles is the cost the whole wire was shaped to avoid.

ONE BATCH ACROSS EVERY SCREEN. The client keys a draw list by its pass and its
mesh and replaces what was there, and every widget shares one mesh, so two
screens sending their own frames for one pass would be the second erasing the
first. FRAMES packs them all together and answers one frame a pass, which also
means a screen costs nothing on the wire beyond its own rows.

HIT TESTING IS AGAINST THE RECTANGLES THE LAYOUT PASS ALREADY COMPUTED, on this
side, and PRESSED is the whole interface a game needs to it. What that costs is
in LGE2/UI/LAYOUT:HIT's docstring: a round trip before anything on screen moves.

THE COORDINATES PRESSED TAKES ARE THE ONES THE TREE WAS LAID OUT IN, AND THE
CALLER CONVERTS. A press arrives in canvas pixels and a screen is usually laid
out in some target's, which is a ratio only the game knows -- it declared both
the target and the pass that magnifies it. Guessing here would be this file
holding an opinion about a render graph it cannot see.")
  (:export #:screen #:defscreen #:named #:screens #:forget #:frames #:pressed
           #:name-of #:tree-of #:font-of #:width-of #:height-of
           #:panel-of #:text-of #:placed-of))
(in-package #:lge2/ui/screen)

(defvar *screens* (d:table))

(defvar *order* (d:box 0)
  "A counter, so screens keep the order they were declared in. Later is on top:
a dialogue declared over a menu takes the press.")

(defvar *emitted* (d:box '())
  "Every pass and layout the last FRAMES put rows in, so the next one can send
an empty draw list to whichever of them no longer has any.")

(defclass screen ()
  ((name :initarg :name :reader name-of)
   (tree :initarg :tree :reader tree-of)
   (font :initarg :font :reader font-of)
   (width :initarg :width :reader width-of)
   (height :initarg :height :reader height-of)
   (panel :initarg :panel :reader panel-of)
   (text :initarg :text :reader text-of)
   (order :initarg :order :reader order-of)
   (placed :initarg :placed :reader placed-of))
  (:documentation "One declared tree and the rectangles it laid out to."))

(defmethod print-object ((s screen) stream)
  (print-unreadable-object (s stream :type t)
    (format stream "~a ~dx~d" (name-of s) (width-of s) (height-of s))))

(defun named (name) (d:at (d:all *screens*) name))

(defun screens ()
  (sort (d:vals (d:all *screens*)) #'< :key #'order-of))

(defun forget (name)
  "Drop the screen called NAME, and say so, so the next resend takes its rows
off the browser instead of leaving them drawn."
  (d:drop! *screens* name)
  (registry:changed :widget name)
  nil)

(defun screen (name &key tree font width height (panel "ui-panel")
                      (text "ui-text"))
  "Declare NAME as the widget tree TREE, laid out in a WIDTH by HEIGHT box.

WIDTH and HEIGHT are in whatever pixels the passes draw in -- an offscreen
target's, usually, rather than the canvas's -- and they are what a :GROW root
fills and what PRESSED's coordinates are measured in.

PANEL and TEXT name the passes boxes and labels are drawn in. They are the
game's, because a pass is where blending, depth and target live and none of
those are a widget's business.

Answers the name, as every registering function in this tree does. Redeclaring
replaces and lays out again, which is what a REPL and a pressed button both
want. The notification follows the KEEP!, so a tree that fails to lay out
notifies nothing and what is on screen is the last one that was whole."
  (unless tree
    (error "screen ~a declares no tree; there is nothing to lay out" name))
  (let ((laid (place:arrange tree :font font :width width :height height)))
    (d:keep! *screens* name
             (make-instance 'screen :name name :tree tree :font font
                                    :width width :height height
                                    :panel panel :text text
                                    :order (d:swap! *order* #'1+)
                                    :placed laid)))
  (registry:changed :widget name)
  name)

(defmacro defscreen (name &body options)
  `(screen ,name ,@options))

(defun frames ()
  "Every declared screen as draw lists, one frame a pass.

Answers NIL when nothing is declared, which is what makes this safe to put in
every game's DECLARED: a game with no widgets sends no widget frames."
  (let ((b (draw:batch)))
    (dolist (s (screens))
      (draw:pack b (placed-of s) (font-of s)
                 :panel-pass (panel-of s) :text-pass (text-of s)))
    (let* ((live (loop :for e :in (draw:batch-entries b)
                       :collect (cons (draw:entry-pass e) (draw:entry-layout e))))
           (stale (set-difference (d:held *emitted*) live :test #'equal)))
      (d:put! *emitted* live)
      (append (draw:frames-of b)
              (loop :for key :in stale
                    :collect (draw:empty-frame (car key) (cdr key)))))))

(defun pressed (x y)
  "What was pressed at X Y: its message, its argument and its id, or nothing.

Three values so a game reads what it needs and no more, and so the commonest
shape is a WHEN on the first one. Later screens are asked last and win, which is
the order they are drawn in.

X and Y are in the pixels the screen was declared with. See this package's note
on why the caller converts."
  (let ((found nil))
    (dolist (s (screens))
      (let ((p (place:hit (placed-of s) x y)))
        (when p (setf found p))))
    (when found
      (let ((node (place:placed-node found)))
        (values (wid:widget-on node)
                (wid:widget-arg node)
                (wid:widget-id node))))))
