(defpackage #:lisp-graphics/wire/render
  (:use #:cl #:lisp-graphics/wire/frame)
  (:documentation "The declared render graph, whole, in one frame.

LAYOUTS, TARGETS AND PASSES TRAVEL TOGETHER BECAUSE THEY NAME EACH OTHER. A
pass names a program and a target, a mesh and a draw list name a layout, and a
client that holds some of the three and not the rest can bind nothing. One
frame is one consistent picture of what the server has declared.

Resent on redefinition exactly as the shaders frame is. Adding a pass, moving a
target to half resolution or widening a vertex row is a redefinition and a
resend rather than a rebuild, which is the difference between trying a
post-process in a second and trying one in ninety.

THIS FRAME COMES FIRST. Every mesh names a layout that has to be here already,
and every draw list names a pass and a layout that have to be here already. A
frame naming something the client does not hold is dropped with a complaint
that names it. It is not drawn as nothing: horror-lge sends its atlas before
its world because the world handler draws a frame the moment it arrives and a
frame drawn with nothing bound is a black one, and a black screen is the one
failure that says nothing at all about its cause.")
  (:export #:render #:render-layouts #:render-targets #:render-passes
           #:+graph-key+))
(in-package #:lisp-graphics/wire/render)

(defparameter +graph-key+ "graph"
  "The one slot a client holds layouts, targets and passes in.

The frame is called RENDER and the thing is called the graph, and this is spelled
for the thing: three registries send it and every one of them means the whole
picture has been redescribed. A key per registry would have a layout change and a
pass change look like different frames to a cache and they are the same frame.")

(defframe render ()
  (layouts :raw)
  (targets :raw)
  (passes :raw))
