(defpackage #:lge2/wire/view
  (:use #:cl #:lge2/wire/frame)
  (:documentation "Where the frame is seen from, what it draws, and what the
pointer did.

THE ENGINE HOLDS NO CAMERA STATE AND HAS NO OPINION ABOUT WHERE A GAME RUNS ITS
SIMULATION. LOOK goes up as pointer deltas and a view matrix comes down, and
that is the whole of the arrangement. A game composes that matrix from ECS
components, from a struct, from a REPL form it typed a second ago, or from
nothing at all if it wants a fixed camera; which of those it does is the game's
business and nothing under src/ may assume otherwise. There is no camera
component, no controller, no default eye height, because every one of those
would be this engine deciding a question the game already answered.

Deltas rather than an angle, because an angle would mean the browser owning the
orientation and the two images then disagreeing about it after a dropped frame.
A delta is the whole of what a pointer event knows and the client has no state
to be wrong about.

PROJECTION AND CAMERA ARE SIXTEEN FLOATS EACH, COLUMN-MAJOR, which is what
uniformMatrix4fv reads with its transpose argument false. WebGL2 rejects a
transpose of true outright, so a row-major matrix here is not a slow path, it
is an error at the call.

DRAWS names a pass and a mesh and carries the instance rows for them. The
layout is a name into what RENDER carried, the same way a mesh's is: one
declaration of a row, and both the side writing the bytes and the side telling
the card how to read them work from it.")
  (:export #:view #:view-projection #:view-camera #:view-eye
           #:draws #:draws-pass #:draws-mesh #:draws-instances
           #:draws-layout #:draws-data
           #:look #:look-dx #:look-dy #:look-buttons))
(in-package #:lge2/wire/view)

(defframe view ()
  (projection :f32-blob)
  (camera :f32-blob)
  (eye :f32-blob))

(defframe draws ()
  (pass :string)
  (mesh :string)
  (instances :int)
  (layout :string)
  (data :u8-blob))

(defframe look (:from :client)
  (dx :float)
  (dy :float)
  (buttons :int))
