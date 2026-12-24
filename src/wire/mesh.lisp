(defpackage #:lisp-graphics/wire/mesh
  (:use #:cl #:lisp-graphics/wire/frame)
  (:documentation "One piece of geometry, and the word that takes it away.

THE LAYOUT IS A NAME AND NOT A DEFINITION. The render frame carries every
declared layout and a mesh names one of them, exactly as the shaders frame
defines the programs and a config names one by string. Carrying the definition
inline would let two meshes sharing a layout ship it twice and disagree about
it, which is the divergence lisp-graphics/gl/layout exists to make impossible.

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
ceiling.

URL IS THE OTHER WAY THE BYTES ARRIVE AND EXACTLY ONE OF THE TWO IS FILLED IN. A
small mesh carries VERTS and INDICES and no URL, which is what it always did; a
large one carries a URL and neither blob, and behind it is one body holding the
index octets and then the vertex octets. Indices first, because a Uint32Array
view wants a byte offset that is a multiple of four and a vertex stride need not
be one; where they end is TRIS times twelve, which this frame already carries.

The point of the URL is not that it is smaller -- it is the same octets and a
third fewer of them without base64. It is that a websocket is the one transport
no browser cache can help with, so the same tileset is paid for again on every
connect and every reconnect, while a content-addressed URL is fetched once and
reused across reloads and tabs. A frame with neither is a complaint and not a
crash: the client says which mesh arrived empty and draws the rest.")
  (:export #:mesh #:mesh-name #:mesh-layout #:mesh-verts #:mesh-indices
           #:mesh-bounds #:mesh-tris #:mesh-url
           #:unmesh #:unmesh-name #:mesh-key))
(in-package #:lisp-graphics/wire/mesh)

(defun mesh-key (name)
  "The one slot a client holds the mesh called NAME in.

MESH AND UNMESH SHARE IT, and that is the whole reason this is a function rather
than a string written twice. Both land in the same slot -- one fills it and one
empties it -- so a drop followed by a redeclaration is two different payloads
under one key and both go. Keyed apart, a mesh redeclared to exactly what it was
before a drop would be seen as bytes the client already had, and the client would
be left holding nothing while the server believed it had sent the geometry."
  (concatenate 'string "mesh/" name))

(defframe mesh ()
  (name :string)
  (layout :string)
  (verts :u8-blob)
  (indices :u32-blob)
  (bounds :f32-blob)
  (tris :int)
  (url :string))

(defframe unmesh ()
  (name :string))
