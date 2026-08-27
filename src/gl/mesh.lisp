(defpackage #:lge2/gl/mesh
  (:use #:cl)
  (:local-nicknames (#:d #:lge2/data)
                    (#:layout #:lge2/gl/layout)
                    (#:registry #:lge2/gl/registry)
                    (#:wire #:lge2/wire/mesh))
  (:documentation "Geometry, declared in the image and sent as a frame.

A mesh is a name, a layout name, the bytes of a vertex buffer, the bytes of an
index buffer, a bounding box and a triangle count. It holds no GL object,
because the image that declares it is not the image that has a card.

INDICES ARE THIRTY-TWO BITS, ALWAYS, AND THE ENGINE OFFERS NO CHOICE.
horror-lge wrote down why: a single forty-four metre floor bakes to fifty-four
thousand vertices against a Uint16 ceiling of sixty-five thousand, so one
storey fits and two do not, and three buildings of four storeys is not close.
Past the limit the indices wrap and the mesh draws garbage rather than failing,
which is the worst way for a limit to be reached. WebGL2 takes UNSIGNED_INT
indices unconditionally -- not an extension, nothing to query -- and doubling
the index buffer costs about a megabyte against geometry already four. An
engine that offered sixteen-bit indices would only be offering that ceiling.

EVERY MESH IS CHECKED AT DECLARATION AND A MESH THAT FAILS DOES NOT REGISTER.
The three checks are the three ways a buffer is quietly wrong: a vertex blob
that is not a whole number of rows draws its last row out of whatever follows
it, an index past the end reads a vertex that is not there, and an index count
that is not a multiple of three leaves a triangle short. None of the three
fails at the draw call; all three come back as geometry that looks nearly
right.")
  (:export #:mesh #:defmesh #:meshes #:named #:forget
           #:name #:layout-name #:verts #:indices #:bounds #:vertices #:tris
           #:payload #:frame #:frames #:unmesh-frame))
(in-package #:lge2/gl/mesh)

(defvar *meshes* (d:table))

(defclass mesh ()
  ((name :initarg :name :reader name)
   (layout-name :initarg :layout-name :reader layout-name)
   (verts :initarg :verts :reader verts)
   (indices :initarg :indices :reader indices)
   (bounds :initarg :bounds :reader bounds)
   (vertices :initarg :vertices :reader vertices)
   (tris :initarg :tris :reader tris)
   (payload :initarg :payload :reader payload))
  (:documentation "One piece of geometry, with the frame that carries it
already built.

PAYLOAD IS THE ENCODED FRAME AND IT IS BUILT ONCE, HERE. horror-lge measured
the other way round: re-encoding one chunk every time it entered a player's
resident set cost 0.46 seconds on the websocket handler thread, blocking it,
and it ran again on every re-entry, so walking out of a building and back in
re-encoded the same nineteen megabytes. Base64 over a vertex buffer is a
function of the buffer and of nothing else, so it belongs to the mesh and not
to the send."))

(defmethod print-object ((m mesh) stream)
  (print-unreadable-object (m stream :type t)
    (format stream "~a ~d vertices, ~d triangles" (name m) (vertices m)
            (tris m))))

(defun named (name)
  (d:at (d:all *meshes*) name))

(defun meshes ()
  (sort (d:vals (d:all *meshes*)) #'string< :key #'name))

(defun forget (name)
  "Drop the mesh called NAME.

Real deletion, and the frame to go with it. horror-lge had none anywhere in its
client: every drop orphaned a vertex array and two buffers, and so did every
resend, because the handler replaced the entry and let the old one go. A
storey's vertex buffer is nine megabytes, so walking a circuit of the compound
left a predecessor on the card at every crossing. Standing still leaked nothing
and every crossing leaked the world.

Notified with the same kind and name a declaration is, because a client holding
geometry the server has dropped is exactly as wrong as one holding stale
geometry. What tells the listener which of the two happened is that NAMED
answers nothing."
  (d:drop! *meshes* name)
  (registry:changed :mesh name))

(defun %vertices (name layout-name verts)
  (unless (vectorp verts)
    (error "the vertices of mesh ~a are ~s; a vertex blob is a vector of octets"
           name (type-of verts)))
  (let ((l (or (layout:named layout-name)
               (error "mesh ~a names layout ~a, which is not declared. A mesh ~
                       cannot derive its own vertex count, so there is nothing ~
                       to check it against and nothing to tell the card"
                      name layout-name))))
    (layout:row-count l (length verts))))

(defun %tris (name indices vertices)
  (unless (vectorp indices)
    (error "the indices of mesh ~a are ~s; an index blob is a vector"
           name (type-of indices)))
  (let ((count (length indices)))
    (unless (zerop (mod count 3))
      (error "mesh ~a has ~d indices, which is ~d short of a whole number of ~
              triangles. The card draws the triangles it has and says nothing ~
              about the one it did not get"
             name count (- 3 (mod count 3))))
    (dotimes (i count)
      (let ((x (aref indices i)))
        (unless (and (integerp x) (<= 0 x) (< x vertices))
          (error "index ~d of mesh ~a is ~s and the mesh has ~d vertices. An ~
                  index past the end reads whatever the buffer is followed by"
                 i name x vertices))))
    (floor count 3)))

(defun %bounds (name bounds)
  (unless (= 6 (length bounds))
    (error "mesh ~a declares ~d bounds; a box is six numbers, x0 y0 z0 x1 y1 ~
            z1. A mesh with no box cannot be culled and cannot be picked, and ~
            a zero box guessed on its behalf puts it at the origin"
           name (length bounds)))
  (map 'vector (lambda (x)
                 (unless (realp x)
                   (error "a bound of mesh ~a is ~s and not a number" name x))
                 (float x 1.0))
       bounds))

(defun mesh (name &key layout verts indices bounds &allow-other-keys)
  "Declare NAME as geometry: VERTS under the layout called LAYOUT, indexed by
INDICES, inside the box BOUNDS.

Answers the name, as every registering function here does. Redeclaring replaces
and re-encodes, which is what a mesh being edited from the REPL wants.

The notification goes out after the KEEP! and not before, so a listener that
resends looks NAME up and finds the payload just encoded. A mesh that fails one
of the three checks never reaches the KEEP! and so notifies nothing: what the
client holds is the last version that was whole."
  (let* ((vertices (%vertices name layout verts))
         (tris (%tris name indices vertices))
         (box (%bounds name bounds)))
    (d:keep! *meshes* name
             (make-instance 'mesh
                            :name name :layout-name layout :verts verts
                            :indices indices :bounds box :vertices vertices
                            :tris tris
                            :payload (wire:mesh :name name :layout layout
                                                :verts verts :indices indices
                                                :bounds box :tris tris))))
  (registry:changed :mesh name)
  name)

(defmacro defmesh (name &body options)
  `(mesh ,name ,@options))

(defun frame (name)
  "The frame for the mesh called NAME, encoded when it was declared and the
same object every time."
  (payload (or (named name) (error "no mesh named ~a is declared" name))))

(defun frames ()
  "Every declared mesh's frame, in name order, for greeting a client that has
just joined."
  (mapcar #'payload (meshes)))

(defun unmesh-frame (name)
  (wire:unmesh :name name))
