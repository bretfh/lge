(defpackage #:lisp-graphics/client/state
  (:use #:cl #:jscl/ffi)
  (:import-from #:lisp-graphics/client/js #:+true+ #:+false+)
  (:import-from #:lisp-graphics/client/gl #:context #:constant)
  (:documentation "Pipeline state, cached, and nothing that knows what is drawn.

It is a second file because gl.lisp went past four hundred lines the moment
blending stopped being something INIT did once and became something a pass
decides. What lives here is exactly that: depth, culling, winding, blending.
What stays in gl.lisp is the context, the enum table, the programs and the
uniform locations -- the uniform setters included, because they read the location
cache that lives beside the programs, and following them here would leave uniform
writes spread across two files to no purpose.

EVERY FUNCTION HERE IS CACHED, AND THE CACHE IS KEYED TO THE CONTEXT IT WAS
RECORDED AGAINST. A redundant enable is a call across into the driver that does
nothing, and a pass that states its whole state each frame makes a dozen of them
a frame; but a cache describing a context that no longer exists is not a cache,
it is a lie, and a second context would otherwise inherit a description of the
first one's state and skip the calls that mattered. Comparing the context costs
one EQ.

INIT leaves blending enabled where the sprite path needs it. This cache is empty
until something asks, so the first call to any function here issues a real GL
call whatever it asks for, and nothing has to be told what INIT left behind.")
  (:export #:blend #:depth-test #:depth-func #:depth-mask #:cull #:winding))
(in-package #:lisp-graphics/client/state)

(defvar *context* nil)
(defvar *state* (new #j:Object))

(defun %changed (key value)
  "Whether KEY is not already VALUE for the current context, remembering VALUE
when it is not."
  (let ((gl (context)))
    (unless (and (eq gl *context*) (not (listp *state*)))
      (setf *context* gl
            *state* (new #j:Object))))
  (let* ((name (oget key "$stateKey")))
    (when (eq name #j:undefined)
      (setf name (jsstring (symbol-name key)) (oget key "$stateKey") name))
    (let ((found (oget *state* name)))
    (cond ((eql found value) nil)
          (t (setf (oget *state* name) value)
             t)))))

(defun %toggle (on key)
  (if on
      ((oget (context) "enable") (constant key))
      ((oget (context) "disable") (constant key))))

(defun blend (on)
  "Turn alpha blending on or off.

IT IS A PASS'S DECISION AND NOT THE CONTEXT'S, which is why it is a function and
not two lines of INIT. The sprite path wants it on: sprites are flat, sorted by
nothing, and their edges are alpha. Opaque geometry wants it off with depth
writes on, because blending unsorted triangles composites them in whatever order
the index buffer happened to hold, and that order changes when the mesh is
rebuilt.

Only the enable moves. The blend equation is set once by INIT and never changes
here, so a pass that turns blending back on gets the same equation every time."
  (when (%changed :blend (and on t))
    (%toggle on :blend)))

(defun depth-test (on)
  "Test fragments against the depth buffer, or do not.

Off is the sprite path: it draws in one plane in the order it was given. On is
what keeps a triangle behind another one behind it, and it does nothing at all
unless the context was created with a depth buffer -- see INIT, where that is
decided once for the life of the page and cannot be revisited."
  (when (%changed :depth-test (and on t))
    (%toggle on :depth-test)))

(defun depth-func (key)
  "How a fragment's depth is compared: :LESS or :LEQUAL.

:LEQUAL for anything drawn twice at the same depth, a second pass over the same
geometry among them, which under :LESS loses every fragment of itself to the
pass before it and looks like a pass that did not run."
  (when (%changed :depth-func key)
    ((oget (context) "depthFunc") (constant key))))

(defun depth-mask (on)
  "Whether fragments write depth as well as reading it.

A DEPTH CLEAR IS SUBJECT TO THIS TOO. Clearing the depth buffer while the write
mask is off does nothing whatever, and the symptom is a frame keeping the
previous frame's depths and dropping most of itself with no message anywhere. A
transparent pass turns writes off and has to turn them back on before the next
clear.

+TRUE+ and +FALSE+ and never NIL: CL NIL reaches JS as an object, which is
truthy, so depthMask given NIL turns writes ON."
  (when (%changed :depth-mask (and on t))
    ((oget (context) "depthMask") (if on +true+ +false+))))

(defun cull (face)
  "Cull FACE, one of :BACK or :FRONT, or nothing at all when FACE is NIL.

A fullscreen pass drawing three vertices out of gl_VertexID has no winding
anybody chose, so it must not be left subject to a rule the world pass set. Turn
culling off for that pass rather than hoping the triangle came out the right way
round on the driver in front of you."
  (when (%changed :cull face)
    (cond ((null face) (%toggle nil :cull-face))
          (t (%toggle t :cull-face)
             ((oget (context) "cullFace") (constant face))))))

(defun winding (key)
  "Which way round a front face is wound: :CCW or :CW."
  (when (%changed :winding key)
    ((oget (context) "frontFace") (constant key))))
