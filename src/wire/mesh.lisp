(defpackage #:lge2/wire/mesh
  (:use #:cl #:lge2/wire/frame)
  (:documentation "One piece of geometry, and the word that takes it away.

THE LAYOUT IS A NAME AND NOT A DEFINITION. The render frame carries every
declared layout and a mesh names one of them, exactly as the shaders frame
defines the programs and a config names one by string. Carrying the definition
inline would let two meshes sharing a layout ship it twice and disagree about
it, which is the divergence lge2/gl/layout exists to make impossible.

That makes an order, and the order is part of the contract. RENDER has to reach
a client before any MESH or DRAWS naming one of its layouts. A frame naming a
layout the client does not hold is dropped with a complaint that names it, and
is never drawn as nothing. horror-lge sends its atlas before its world for the
same reason and says so: the world handler draws a frame the moment it arrives,
and a frame drawn with no texture bound is a black one. A black screen says
nothing about its cause.

INDICES ARE THIRTY-TWO BITS AND THERE IS NO SIXTEEN-BIT CASE. horror-lge
measured a single forty-four metre floor at fifty-four thousand vertices
against a Uint16 ceiling of sixty-five thousand, so one storey fits and two do
not; past the limit the indices wrap and the mesh draws garbage rather than
failing. WebGL2 takes UNSIGNED_INT indices unconditionally and there is nothing
to query, so an engine that offered the choice would only be offering the
ceiling.")
  (:export #:mesh #:mesh-name #:mesh-layout #:mesh-verts #:mesh-indices
           #:mesh-bounds #:mesh-tris
           #:unmesh #:unmesh-name))
(in-package #:lge2/wire/mesh)

(defframe mesh ()
  (name :string)
  (layout :string)
  (verts :u8-blob)
  (indices :u32-blob)
  (bounds :f32-blob)
  (tris :int))

(defframe unmesh ()
  (name :string))
