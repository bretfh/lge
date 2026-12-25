(defpackage #:lisp-graphics/ui/screen
  (:use #:cl)
  (:local-nicknames (#:d #:lisp-graphics/data)
                    (#:registry #:lisp-graphics/gl/registry)
                    (#:draw #:lisp-graphics/ui/draw) (#:ui #:lisp-graphics/ui/runtime) (#:core #:lisp-graphics/core)
                    (#:place #:lisp-graphics/ui/layout)
                    (#:wid #:lisp-graphics/ui/widget))
  (:documentation "A named widget tree, declared like anything else this engine
draws.

A SCREEN IS A DECLARATION AND NOT A CALL. It goes in a registry, it announces
itself, and lisp-graphics/game/serve resends it: redeclare a menu at a live REPL and the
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
in LISP-GRAPHICS/UI/LAYOUT:HIT's docstring: a round trip before anything on screen moves.

A SCREEN MAY BELONG TO ONE CLIENT. It is state and not shape -- lisp-graphics/game/serve
says so in as many words -- and a menu is one player's: two people in one world
do not open the same options page by one of them pressing Escape. A screen
declared with an OWNER is packed, sent and hit-tested for that client alone,
beside the shared screens everybody sees; FRAMES, PRESSED and NAMED take the
owner as their last argument and answer for a viewer rather than for the
registry. Nothing about a screen with no owner changed.

THE COORDINATES PRESSED TAKES ARE THE ONES THE TREE WAS LAID OUT IN, AND THE
CALLER CONVERTS. A press arrives in canvas pixels and a screen is usually laid
out in some target's, which is a ratio only the game knows -- it declared both
the target and the pass that magnifies it. Guessing here would be this file
holding an opinion about a render graph it cannot see.")
  (:export #:draw-screens #:screen #:defscreen #:named #:screens #:forget #:forget-owner
           #:owners #:viewers-of #:frames #:pressed #:viewer #:input
           #:name-of #:owner-of #:tree-of #:font-of #:width-of #:height-of
           #:panel-of #:text-of #:placed-of))
(in-package #:lisp-graphics/ui/screen)

(defvar *screens* (d:table)
  "Every declared screen, under a key that is its name for a shared one and its
owner and name for an owned one.")

(defvar *order* (d:box 0)
  "A counter, so screens keep the order they were declared in. Later is on top:
a dialogue declared over a menu takes the press.")

(defvar *emitted* (d:table)
  "Per viewer, every pass and layout the last FRAMES put rows in, so the next one
can send an empty draw list to whichever of them no longer has any. A viewer is
an owner, or the empty string for whoever sees only the shared screens.")

(defclass screen ()
  ((name :initarg :name :reader name-of)
   (viewers :initform (d:table) :reader viewers)
   (owner :initarg :owner :reader owner-of :initform nil)
   (tree :initarg :tree :reader tree-of)
   (font :initarg :font :reader font-of)
   (width :initarg :width :reader width-of)
   (height :initarg :height :reader height-of)
   (panel :initarg :panel :reader panel-of)
   (text :initarg :text :reader text-of)
   (order :initarg :order :reader order-of)
   (placed :initarg :placed :reader placed-of))
  (:documentation "One declared tree and the rectangles it laid out to."))

(defun %viewer (owner) (or owner ""))
(defclass screen-scene (ui:ui-scene)
  ((screen :initarg :screen :reader screen-source)
   (lock :initform (lisp-graphics/implementation:make-mutex :name "screen viewer") :reader viewer-lock)))
(defmethod ui:view ((scene screen-scene) host) (tree-of (screen-source scene)))
(defmethod ui:present ((out draw:atlas-backend) (host ui:application))
  "Share immutable layout while keeping focus, capture and scroll local to each viewer."
  (setf (draw::atlas-backend-host out) host
        (ui:app-surface host) (draw::atlas-backend-font out))
  (let ((scene (ui:app-scene host)))
    (if (typep scene 'screen-scene)
        (let ((screen (screen-source scene)))
          (ui:paint-tree host (placed-of screen) (list 0 0 (width-of screen) (height-of screen)) nil)
          (when (ui:app-overlay host) (ui:compose-overlay host)))
        (progn
          (setf (draw:atlas-backend-batch out) (draw:batch))
          (call-next-method)))))

(defun viewer (screen &optional owner)
  "The interaction state of one viewer. A private declaration is owner-only."
  (unless (or (null (owner-of screen)) (equal (owner-of screen) owner))
    (error "Screen belongs to another viewer"))
  (let ((key (%viewer owner)))
    (or (d:at (d:all (viewers screen)) key)
        (let* ((scene (make-instance 'screen-scene :screen screen))
               (out (draw:make-atlas-backend :batch (draw:batch) :font (font-of screen)
                                             :panel (panel-of screen) :text (text-of screen)))
               (host (ui:make-app :scene scene :backend out
                                  :width (width-of screen) :height (height-of screen))))
          (core:mount scene host)
          (d:claim (viewers screen) key host)))))

(defun submit (host batch &optional events)
  (lisp-graphics/implementation:with-recursive-lock ((viewer-lock (ui:app-scene host)))
    (let ((out (ui:app-backend host)))
      (setf (draw:atlas-backend-batch out) batch)
      (unwind-protect
           (progn (ui:invalidate host) (core:drive (ui:app-scene host) :events events))
        (setf (draw:atlas-backend-batch out) nil)))))

(defun input (screen event &optional owner)
  "Route a normalized input event to a viewer and return its current inspection state."
  (let ((host (viewer screen owner)))
    (when (zerop (ui:app-frame host)) (submit host (draw:batch)))
    (submit host (draw:batch) (list event))
    (ui:snapshot host)))

(defmethod print-object ((s screen) stream)
  (print-unreadable-object (s stream :type t)
    (format stream "~a~@[ of ~a~] ~dx~d"
            (name-of s) (owner-of s) (width-of s) (height-of s))))

(defun %key (owner name)
  (if owner (format nil "~a@~a" owner name) name))

(defun viewers-of (key)
  "Who a change to the screen under KEY reaches: a list of one owner, or :ALL.

THE KEY IS WHAT THE REGISTRY IS TOLD, and it carries the owner for exactly this:
a resend that repacked every viewer's screens whenever any one viewer's menu
moved was quadratic in the players, and sixteen visitors watching sixteen boot
screens blink put a tick at a hundred milliseconds."
  (let ((at (position #\@ key)))
    (if at (list (subseq key 0 at)) :all)))

(defun named (name &optional owner)
  (d:at (d:all *screens*) (%key owner name)))

(defun %seen-by (owner)
  (remove-if-not (lambda (s) (or (null (owner-of s)) (equal owner (owner-of s))))
                 (d:vals (d:all *screens*))))

(defun screens (&optional owner)
  "Every screen a viewer called OWNER sees -- the shared ones and its own -- in
the order they were declared."
  (sort (%seen-by owner) #'< :key #'order-of))

(defun owners ()
  "Every owner that has a screen declared."
  (remove-duplicates (remove nil (mapcar #'owner-of (d:vals (d:all *screens*))))
                     :test #'equal))

(defun forget (name &optional owner)
  "Drop the screen called NAME, and say so, so the next resend takes its rows
off the browser instead of leaving them drawn."
  (d:drop! *screens* (%key owner name))
  (registry:changed :widget (%key owner name))
  nil)

(defun forget-owner (owner)
  "Drop every screen OWNER declared and what it was last sent. What a client
leaving wants, so that a registry keyed by client does not grow with every
visitor who ever opened a menu."
  (dolist (s (d:vals (d:all *screens*)))
    (d:drop! (viewers s) (%viewer owner))
    (when (equal owner (owner-of s))
      (d:drop! *screens* (%key owner (name-of s)))))
  (d:drop! *emitted* (%viewer owner))
  nil)

(defun screen (name &key tree font width height (panel "ui-panel")
                      (text "ui-text") owner)
  "Declare NAME as the widget tree TREE, laid out in a WIDTH by HEIGHT box.

WIDTH and HEIGHT are in whatever pixels the passes draw in -- an offscreen
target's, usually, rather than the canvas's -- and they are what a :GROW root
fills and what PRESSED's coordinates are measured in.

PANEL and TEXT name the passes boxes and labels are drawn in. They are the
game's, because a pass is where blending, depth and target live and none of
those are a widget's business.

OWNER is the client this screen is for, or NIL for everyone. Two owners may
declare one name and neither sees the other's.

Answers the name, as every registering function in this tree does. Redeclaring
replaces and lays out again, which is what a REPL and a pressed button both
want. The notification follows the KEEP!, so a tree that fails to lay out
notifies nothing and what is on screen is the last one that was whole."
  (unless tree
    (error "screen ~a declares no tree; there is nothing to lay out" name))
  (let ((laid (place:arrange tree :font font :width width :height height)))
    (d:keep! *screens* (%key owner name)
             (make-instance 'screen :name name :owner owner :tree tree :font font
                                    :width width :height height
                                    :panel panel :text text
                                    :order (d:swap! *order* #'1+)
                                    :placed laid)))
  (registry:changed :widget (%key owner name))
  name)

(defmacro defscreen (name &body options)
  `(screen ,name ,@options))

(defun frames (&optional owner)
  "Every screen the viewer called OWNER sees, as draw lists, one frame a pass.

Answers NIL when nothing is declared, which is what makes this safe to put in
every game's DECLARED: a game with no widgets sends no widget frames."
  (let ((b (draw:batch)))
    (dolist (s (screens owner))
      (submit (viewer s owner) b))
    (let* ((live (loop :for e :in (draw:batch-entries b)
                       :collect (cons (draw:entry-pass e) (draw:entry-layout e))))
           (viewer (%viewer owner))
           (stale (set-difference (d:at (d:all *emitted*) viewer) live
                                  :test #'equal)))
      (d:keep! *emitted* viewer live)
      (append (draw:frames-of b)
              (loop :for key :in stale
                    :collect (draw:empty-frame (car key) (cdr key)))))))

(defun pressed (x y &optional owner)
  "What was pressed at X Y by the viewer called OWNER: its message, its
argument and its id, or nothing.

Three values so a game reads what it needs and no more, and so the commonest
shape is a WHEN on the first one. Later screens are asked last and win, which is
the order they are drawn in.

X and Y are in the pixels the screen was declared with. See this package's note
on why the caller converts."
  (let ((found nil))
    (dolist (s (screens owner))
      (let ((host (viewer s owner)))
        (when (zerop (ui:app-frame host)) (submit host (draw:batch)))
        (when (ui:app-overlay host) (setf found nil))
        (let ((item (find-if (lambda (e)
                               (and (wid:widget-on (ui:entry-node e))
                                    (place:contains-point-p (ui:bounds e) x y)))
                             (ui:app-controls host))))
          (when item (setf found (and (ui:enabled item) (ui:entry-placed item)))))))
    (when found
      (let ((node (place:placed-node found)))
        (values (wid:widget-on node)
                (wid:widget-arg node)
                (wid:widget-id node))))))

(dolist (table '(*screens* *order* *emitted*))
  (lisp-graphics/gl/bulk:local-table table))

(defun draw-screens (host &optional owner)
  "Submit this viewer's retained screens through the same draw path as the scene."
  (let ((batch (draw:batch)))
    (dolist (screen (screens owner)) (submit (viewer screen owner) batch))
    (dolist (entry (draw:batch-entries batch))
      (lisp-graphics/render:draw host (draw:entry-pass entry) :pass (draw:entry-pass entry)
                                :mesh draw:+quad-mesh+ :instances (draw:entry-count entry)
                                :layout (draw:entry-layout entry) :data (draw::entry-data entry)))))
