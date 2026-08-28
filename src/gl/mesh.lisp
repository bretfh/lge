(defpackage #:lge2/gl/mesh
  (:use #:cl)
  (:local-nicknames (#:d #:lge2/data)
                    (#:bulk #:lge2/gl/bulk)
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
right.

GEOMETRY THAT IS TOO BIG FOR A FRAME GOES OVER HTTP INSTEAD OF GETTING A BIGGER
FRAME. Over LGE2/GL/BULK:*LIMIT* octets the two buffers are registered as one
asset and the frame carries a URL where the blobs were, which is one fetch a
browser caches rather than a megabyte on every connect and every reconnect.

THE INDICES COME FIRST IN THAT BODY, and that is alignment and not taste. The
client makes a Uint32Array view onto the octets it fetched; a typed array view
needs a byte offset that is a multiple of four, and a vertex row's stride is
whatever the layout derived it to be, which for a row of octets is not. First in
the body is offset zero, and offset zero is aligned to everything. Where they
end is TRIS times three times four, which the frame already carries and nothing
has to be told twice.")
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
answers nothing.

THE ASSET GOES WITH IT. Geometry whose buffers went over HTTP leaves its old
body behind when it is redeclared, so that a client which was mid-fetch is not
handed a 404 by the redefinition; a forget is the moment there is nothing left
for that body to be the body of."
  (d:drop! *meshes* name)
  (bulk:unship :mesh name)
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

(defun %index-octets (indices)
  "INDICES as little-endian thirty-two bit octets.

The wire's own U32-BLOB answers base64, which is the wrong end of this: what
goes over HTTP is bytes and turning them into text first only to have the
browser turn them back is the whole cost the other transport exists to avoid."
  (let ((out (make-array (* 4 (length indices))
                         :element-type '(unsigned-byte 8))))
    (dotimes (i (length indices) out)
      (let ((x (aref indices i)))
        (dotimes (k 4)
          (setf (aref out (+ (* i 4) k)) (ldb (byte 8 (* k 8)) x)))))))

(defun %payload (name layout verts indices box tris)
  "The frame for one mesh, with its buffers in it or a URL where they were.

INDICES THEN VERTS, for the alignment reason this file's own documentation
gives. Both blobs go absent together: a frame with a URL and half its bytes
would be a frame the client has to decide about, and there is nothing to decide."
  (let ((url (bulk:ship :mesh name (list (%index-octets indices) verts))))
    (wire:mesh :name name :layout layout
               :verts (and (null url) verts)
               :indices (and (null url) indices)
               :bounds box :tris tris :url url)))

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
                            :payload (%payload name layout verts indices
                                               box tris))))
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
