(defpackage #:lisp-graphics/gl/pass
  (:use #:cl)
  (:local-nicknames (#:d #:lisp-graphics/data)
                    (#:layout #:lisp-graphics/gl/layout)
                    (#:program #:lisp-graphics/gl/program)
                    (#:target #:lisp-graphics/gl/target)
                    (#:picture #:lisp-graphics/gl/texture)
                    (#:registry #:lisp-graphics/gl/registry)
                    (#:wire #:lisp-graphics/wire/render))
  (:documentation "One step of the frame: a program, somewhere to put it, and
the state it runs under.

STATE BELONGS TO THE PASS AND NOT TO A GLOBAL. src/client/gl.lisp enables blend
once at context creation and never turns it off again, which is right for the
one thing it draws and wrong the moment there are two: opaque geometry wants
blending off with depth writes on, and the overlay above it wants the reverse.
State set once and inherited is state nobody can reason about locally, and the
symptom is a pass that draws correctly on its own and wrongly after another
pass ran first.

WINDING BELONGS HERE TOO, AND CULLING IS A CORRECTNESS FIX RATHER THAN A
SAVING. In a world built of butted boxes a wall's bottom cap is exactly
coplanar with the floor it stands on and a lintel's end cap with the cap of the
wall beside it. Drawn two-sided those pairs z-fight, which horror-lge saw as a
seam down every door jamb and around every skirting; culled, the face turned
away is simply not drawn.

PASSES ARE PRIORITY-ORDERED, the way the GLSL fragments in lisp-graphics/gl/shader are,
so a game inserts a pass between two others without renumbering anything. Ties
break on name, so the order is the same in two images and the same twice in
one.

A PASS NAMING A PROGRAM OR A TARGET THAT IS NOT DECLARED DOES NOT REGISTER. An
undeclared name here is a black screen with nothing anywhere saying why, which
is the one failure that costs an afternoon rather than a minute.")
  (:export #:pass #:defpass #:passes #:named #:forget
           #:name #:program-name #:target-name #:priority #:kind
           #:clear #:clear-mask #:depth-test #:depth-func #:depth-write
           #:cull #:winding #:blend #:textures
           #:+kinds+ #:+depth-funcs+ #:+faces+ #:+windings+ #:+blends+
           #:+clear-bits+ #:wire #:frame))
(in-package #:lisp-graphics/gl/pass)

(defvar *passes* (d:table))

(defparameter +kinds+
  '(:draws :fullscreen)
  "What a pass draws. :DRAWS consumes the tick's draw list, filtered to this
pass. :FULLSCREEN draws three vertices from gl_VertexID with no buffer bound at
all, which is how a present or a post-process works. Three and not six: one
triangle covering the viewport has no seam down the diagonal that two would
have, and it rasterises fewer quads doing it.")

(defparameter +depth-funcs+
  '((:never "NEVER") (:less "LESS") (:equal "EQUAL") (:lequal "LEQUAL")
    (:greater "GREATER") (:notequal "NOTEQUAL") (:gequal "GEQUAL")
    (:always "ALWAYS")))

(defparameter +faces+
  '((:back "BACK") (:front "FRONT") (:both "FRONT_AND_BACK"))
  "Which face is culled. NIL is culling disabled, which is what a fullscreen
pass and a two-sided sprite want.")

(defparameter +windings+
  '((:ccw "CCW") (:cw "CW")))

(defparameter +blends+
  '((:alpha "SRC_ALPHA" "ONE_MINUS_SRC_ALPHA")
    (:add "SRC_ALPHA" "ONE")
    (:premultiplied "ONE" "ONE_MINUS_SRC_ALPHA"))
  "A blend mode as its pair of factors. NIL is blending disabled, which is what
opaque geometry wants and what it does not get from a context that enabled
blending once and forgot.")

(defparameter +clear-bits+
  '((:colour "COLOR_BUFFER_BIT") (:depth "DEPTH_BUFFER_BIT")
    (:stencil "STENCIL_BUFFER_BIT")))

(defun %of (table what key)
  (let ((found (assoc key table)))
    (unless found
      (error "~s is not ~a; it must be one of ~{~a~^ ~}"
             key what (mapcar #'first table)))
    found))

(defun %depth-func (key) (second (%of +depth-funcs+ "a depth function" key)))

(defun %face (key) (and key (second (%of +faces+ "a face to cull" key))))

(defun %winding (key) (second (%of +windings+ "a winding" key)))

(defun %blend (key) (and key (rest (%of +blends+ "a blend mode" key))))

(defun %clear-bit (key) (second (%of +clear-bits+ "a buffer to clear" key)))

(defclass pass ()
  ((name :initarg :name :reader name)
   (program-name :initarg :program-name :reader program-name)
   (target-name :initarg :target-name :reader target-name)
   (priority :initarg :priority :reader priority)
   (kind :initarg :kind :reader kind)
   (clear :initarg :clear :reader clear)
   (clear-mask :initarg :clear-mask :reader clear-mask)
   (depth-test :initarg :depth-test :reader depth-test)
   (depth-func :initarg :depth-func :reader depth-func)
   (depth-write :initarg :depth-write :reader depth-write)
   (cull :initarg :cull :reader cull)
   (winding :initarg :winding :reader winding)
   (blend :initarg :blend :reader blend)
   (textures :initarg :textures :reader textures))
  (:documentation "One pass, with every piece of state it needs written down.
Nothing here is inherited from the pass before it and nothing here leaks into
the pass after it."))

(defmethod print-object ((p pass) stream)
  (print-unreadable-object (p stream :type t)
    (format stream "~a ~a ~a -> ~a at ~d"
            (name p) (kind p) (program-name p) (target-name p) (priority p))))

(defun named (name)
  (d:at (d:all *passes*) name))

(defun passes ()
  "Every declared pass in run order: priority first, then name, so a tie is
broken the same way twice."
  (sort (d:vals (d:all *passes*))
        (lambda (a b)
          (or (< (priority a) (priority b))
              (and (= (priority a) (priority b))
                   (string< (name a) (name b)))))))

(defun forget (name)
  "Drop the pass called NAME, and say so, because a client that goes on running
a step this image has taken out of the graph draws something nobody declared."
  (d:drop! *passes* name)
  (registry:changed :pass name))

(defun %clear (name clear mask)
  (dolist (bit mask) (%clear-bit bit))
  (when (and clear (/= 4 (length clear)))
    (error "pass ~a clears to ~d numbers; a colour is four, r g b a"
           name (length clear)))
  (when (and (member :colour mask) (null clear))
    (error "pass ~a clears the colour buffer and declares no colour to clear ~
            it to. Clearing to whatever the pass before it left is a bug that ~
            looks like a pass that draws nothing"
           name))
  (and clear (map 'vector (lambda (x) (float x 1.0)) clear)))

(defun pass (name &key program target (priority 0) (kind :draws) clear
                    clear-mask depth-test (depth-func :lequal) (depth-write t)
                    cull (winding :ccw) blend textures &allow-other-keys)
  "Declare NAME as a pass running PROGRAM into TARGET.

Answers the name, as every registering function here does. Every state option
has a value here whether the caller gave one or not, because a pass that says
nothing about blending still has to turn it off.

The notification goes out after the KEEP! and not before, so a listener that
rebuilds the graph frame builds it from the pass just declared. A pass naming a
program, a target or a texture that is not declared never reaches the KEEP! and
notifies nothing: the client keeps running the graph it has, which is the last
one that could be drawn."
  (unless (member kind +kinds+)
    (error "pass ~a is of kind ~s; it must be one of ~{~a~^ ~}"
           name kind +kinds+))
  (unless (program:named program)
    (error "pass ~a names program ~s, which is not declared. The client would ~
            bind nothing and draw a black frame with nothing anywhere saying ~
            why"
           name program))
  (unless (target:named target)
    (error "pass ~a names target ~s, which is not declared. Every pass ends at ~
            a declared target and ~a is the one that means the canvas"
           name target target:+screen+))
  (dolist (bound textures)
    (unless (and (consp bound) (stringp (car bound)) (stringp (cdr bound)))
      (error "pass ~a binds ~s, which is not a (texture . uniform) pair" name bound))
    (unless (picture:named (car bound))
      (error "pass ~a binds texture ~s, which is not declared. A sampler left ~
              unbound reads unit zero, so the pass would draw whatever the ~
              previous one happened to leave there"
             name (car bound))))
  (unless (realp priority)
    (error "pass ~a has priority ~s, which is not a number" name priority))
  (let ((box (%clear name clear clear-mask)))
    (%depth-func depth-func)
    (%face cull)
    (%winding winding)
    (%blend blend)
    (d:keep! *passes* name
             (make-instance 'pass
                            :name name :program-name program
                            :target-name target :priority priority :kind kind
                            :clear box :clear-mask clear-mask
                            :depth-test (and depth-test t)
                            :depth-func depth-func
                            :depth-write (and depth-write t)
                            :cull cull :winding winding :blend blend
                            :textures textures)))
  (registry:changed :pass name)
  name)

(defmacro defpass (name &body options)
  `(pass ,name ,@options))

(defun wire (p)
  "PASS as the client will be told about it. Every enum is a name and never a
number, the way a layout's field types are: the client reads them off the
context once, because on a WebGL2RenderingContext they are prototype getters."
  (let ((table (make-hash-table :test 'equal)))
    (setf (gethash "name" table) (name p)
          (gethash "program" table) (program-name p)
          (gethash "target" table) (target-name p)
          (gethash "priority" table) (priority p)
          (gethash "kind" table) (string-downcase (symbol-name (kind p)))
          (gethash "clear" table) (clear p)
          (gethash "clear-mask" table)
          (coerce (mapcar #'%clear-bit (clear-mask p)) 'vector)
          (gethash "textures" table)
          (coerce (mapcar (lambda (bound)
                            (let ((one (make-hash-table :test 'equal)))
                              (setf (gethash "texture" one) (car bound)
                                    (gethash "uniform" one) (cdr bound))
                              one))
                          (textures p))
                  'vector)
          (gethash "depth-test" table) (depth-test p)
          (gethash "depth-func" table) (%depth-func (depth-func p))
          (gethash "depth-write" table) (depth-write p)
          (gethash "cull" table) (%face (cull p))
          (gethash "winding" table) (%winding (winding p))
          (gethash "blend" table)
          (let ((pair (%blend (blend p))))
            (and pair (coerce pair 'vector))))
    table))

(defun frame ()
  "The declared render graph, whole: every layout, every target and every pass
in run order.

One frame and not three, because they name each other. A pass names a program
and a target, a mesh and a draw list name a layout, and a client holding some
of them and not the rest can bind nothing. This frame has to reach a client
before any mesh or draw list that names one of its layouts."
  (wire:render
   :layouts (coerce (mapcar (lambda (l) (layout:wire (layout:name l)))
                            (layout:layouts))
                    'vector)
   :targets (coerce (mapcar #'target:wire (target:targets)) 'vector)
   :passes (coerce (mapcar #'wire (passes)) 'vector)))
