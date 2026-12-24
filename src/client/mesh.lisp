(defpackage #:lisp-graphics/client/mesh
  (:use #:cl #:jscl/ffi)
  (:import-from #:lisp-graphics/client/js #:+true+ #:+false+ #:+null+ #:aget #:alen #:say)
  (:import-from #:lisp-graphics/client/asset #:fetch-bytes #:cancel-fetch)
  (:import-from #:lisp-graphics/client/gl #:context #:constant #:constant-named)
  (:import-from #:lisp-graphics/client/kernel #:define-kernel)
  (:documentation "Meshes on the card, held by name, and nothing that knows what
a mesh is of.

A mesh here is a vertex array, a vertex buffer, an index buffer and a count. The
bytes arrive already packed and a LAYOUT that arrived with them says how to read
them, so no offset, stride or type is written down in this file: the side that
wrote the buffer and the side that tells the card how to read it come from one
declaration and cannot drift apart.

The registries are alists rebuilt on write, the way *PROGRAMS* is in gl.lisp, and
the handles are plain JS objects. There is no DEFCLASS and no DEFSTRUCT anywhere
in this client, and nothing here is going to be the first to find out how JSCL
feels about a SETF accessor.

A NAME OWNS ITS BUFFERS AND FREES THEM WHEN IT IS REPLACED. horror-lge shipped
with no deletion anywhere in its client and leaked a VAO and two buffers on every
drop and every resend; the same mistake here would leak a mesh per edit, and
editing is how this engine is meant to be used.")
  (:export #:add-mesh #:add-mesh-url #:drop-mesh #:draw-mesh #:mesh-named
           #:mesh-box #:add-instances #:drop-instances #:draw-instanced
           #:instances-named #:bind-nothing #:*planes* #:visible-p))
(in-package #:lisp-graphics/client/mesh)

(defvar *meshes* '())
(defvar *instances* '())

(defvar *mesh-at* (new #j:Object)
  "A PROPERTY LOOKUP AND NOT A LIST WALK, for the same reason GL.LISP's
*LOCATIONS* is one: MESH-NAMED is reached once per draw, RENDER:%DRAWS-FOR
calls it for every entry it keeps, and a JSCL string is an array of
characters -- so ASSOC with STRING= walks the alist and then walks the name a
character at a time. Measured on the compound with Chrome's profiler: CHAR=
7.60 ms, STRING= 6.63 ms and the list walk 5.12 ms of a 30 ms frame.

THE ALIST STAYS AS THE RECORD. It is what FORGET and the declare path edit
and what nothing reads per frame; these two tables are the index onto it.")
(defvar *instances-at* (new #j:Object))

(defun %at (table name)
  (let ((found (oget table name)))
    (if (eq found #j:undefined) nil found)))

(defun mesh-named (name) (%at *mesh-at* name))

(defun instances-named (name) (%at *instances-at* name))

(defun mesh-box (mesh)
  "MESH's axis-aligned bounds as the six floats x0 y0 z0 x1 y1 z1, or NIL.

KEPT BECAUSE SOMETHING FINALLY READS THEM. LISP-GRAPHICS/GL/MESH refuses to declare a
mesh without a box and LISP-GRAPHICS/WIRE/MESH has carried one across since the frame was
written, and this file dropped it on arrival -- so the frame loop had no way to
ask where a mesh was and drew every draw list it held, whichever way the camera
was pointing. See LISP-GRAPHICS/CLIENT/RENDER:%DRAWS-FOR.

NIL for a mesh uploaded without one, which is not an error here: a caller that
went round LISP-GRAPHICS/GL/MESH is a caller that gets drawn unconditionally, which is
what it got before."
  (let ((box (oget mesh "box")))
    (if (or (null box) (eq box #j:undefined)) nil box)))

(defun %gl-type (field)
  (let ((held (oget field "$gl")))
    (if (eq held #j:undefined)
        (progn
          (setf (oget field "$integer") (if (clbool (oget field "integer")) +true+ +false+)
                (oget field "$normalise") (if (clbool (oget field "normalise")) +true+ +false+))
          (setf (oget field "$gl") (constant-named (clstring (oget field "type")))))
        held)))

(defun %attribs (layout base divisor)
  "Tell the card how to read LAYOUT's rows, one attribute a field, and answer how
many fields that was.

Components, type, offset and stride all come off the layout the server derived,
so nothing here is written down a second time and nothing here can disagree with
the code that packed the bytes. LOCATION is the field's index in declaration
order, which is what binds it to a layout(location=N) in the shader, and BASE
shifts the whole layout up -- which is how an instance layout takes the locations
after a vertex layout's without either of them knowing about the other.

INTEGER and NORMALISE are read with CLBOOL, which is the correct reader for a
wire boolean and not merely a convenient one. It answers T for JS true, NIL for
JS false, JS null and JS undefined, and SIGNALS A TYPE ERROR for anything else,
so a field whose normalise arrived as a number or a string is a loud error rather
than a quietly normalised attribute. A helper written to be forgiving about it
would throw exactly that away, which is why there is not one.

An integer field must go through vertexAttribIPointer. Read by
vertexAttribPointer it is converted to a float on the way in, so a joint index of
3 arrives in an int slot as whatever 3.0 becomes and the skin binds to the wrong
bone -- with no error, because nothing about it is illegal."
  (let* ((gl (context))
         (stride (oget layout "stride"))
         (fields (oget layout "fields"))
         (count (alen fields)))
    (dotimes (i count count)
      (let* ((field (aget fields i))
             (where (+ base (oget field "location")))
             (kind (%gl-type field))
             (components (oget field "components"))
             (offset (oget field "offset")))
        ((oget gl "enableVertexAttribArray") where)
        (if (eq (oget field "$integer") +true+)
            ((oget gl "vertexAttribIPointer") where components kind stride offset)
            ((oget gl "vertexAttribPointer") where components kind
             (oget field "$normalise")
             stride offset))
        (when (plusp divisor)
          ((oget gl "vertexAttribDivisor") where divisor))))))

(defun drop-mesh (name)
  (cancel-fetch (concatenate 'string "mesh/" name))
  (%delete-mesh name))

(defun %delete-mesh (name)
  "Delete the mesh called NAME: its vertex array and both its buffers.

ACTUALLY DELETE THEM. horror-lge shipped with no deletion anywhere in its client
-- grep deleteBuffer and the answer was nothing at all -- so every drop frame
orphaned a VAO and two buffers, and so did every re-sent chunk, because the
handler replaced the registry entry and let the old one go. A storey's vertex
buffer is nine megabytes, and walking a circuit of the compound drops and re-adds
the far buildings over and over: standing still leaked nothing and every crossing
leaked the world. A mesh replaced by one of the same name has to free the one it
replaces, and that is what ADD-MESH calls this for."
  (let ((mesh (mesh-named name)))
    (when mesh
      (let ((gl (context)))
        ((oget gl "deleteVertexArray") (oget mesh "vao"))
        ((oget gl "deleteBuffer") (oget mesh "vbo"))
        ((oget gl "deleteBuffer") (oget mesh "ibo")))
      (setf *meshes* (remove name *meshes* :key #'car :test #'string=))
      ((oget #j:Reflect "deleteProperty") *mesh-at* (jsstring name))
      name)))

(defun add-mesh (name layout verts indices &optional box)
  (cancel-fetch (concatenate 'string "mesh/" name))
  (%upload-mesh name layout verts indices box))

(defun %upload-mesh (name layout verts indices box)
  "Upload VERTS and INDICES as the mesh called NAME, to be read under LAYOUT.

VERTS is a Uint8Array and INDICES a Uint32Array. This file does not know or care
what the bytes mean; the layout says how to walk them and the shader says what
they are for. Both go up STATIC_DRAW, which is the truth about a mesh: the rows
that change every frame are instances, and they live in ADD-INSTANCES.

The number of vertex fields is recorded on the mesh, because that is where an
instance layout's locations start, and so is BOX -- the six floats the mesh was
declared with, which is what lets the frame loop cull it. See MESH-BOX.

The vertex array is unbound at the end. The ELEMENT_ARRAY_BUFFER binding is part
of vertex array state, so a VAO left bound here would quietly capture the next
index buffer anybody uploaded."
  (%delete-mesh name)
  (let* ((gl (context))
         (vao ((oget gl "createVertexArray")))
         (vbo ((oget gl "createBuffer")))
         (ibo ((oget gl "createBuffer")))
         (mesh (new #j:Object)))
    ((oget gl "bindVertexArray") vao)
    ((oget gl "bindBuffer") (constant :array-buffer) vbo)
    ((oget gl "bufferData") (constant :array-buffer) verts (constant :static-draw))
    (setf (oget mesh "vao") vao
          (oget mesh "vbo") vbo
          (oget mesh "ibo") ibo
          (oget mesh "count") (alen indices)
          (oget mesh "box") box
          (oget mesh "fields") (%attribs layout 0 0))
    ((oget gl "bindBuffer") (constant :element-array-buffer) ibo)
    ((oget gl "bufferData") (constant :element-array-buffer) indices
     (constant :static-draw))
    ((oget gl "bindVertexArray") +null+)
    (setf *meshes* (cons (cons name mesh)
                         (remove name *meshes* :key #'car :test #'string=)))
    (setf (oget *mesh-at* name) mesh)
    name))

(defun %split (bytes tris)
  "One fetched body as its two buffers: the indices, then the vertices.

INDICES FIRST IN THE BODY, AND THAT IS ALIGNMENT AND NOT TASTE. A Uint32Array
laid over an ArrayBuffer wants a byte offset that is a multiple of four, and a
vertex row's stride is whatever the layout derived, which for a row of octets is
not. At offset zero there is nothing to be misaligned about. How many indices
there are is three per triangle and the frame already carried the triangles, so
nothing about the split is written down on both sides of the wire.

A VIEW AND NOT A COPY. Both halves look straight into the ArrayBuffer that
arrived; bufferData reads a view exactly as it reads an array, and copying
twenty megabytes to hand the same bytes to the same call is the cost the whole
transport was changed to avoid."
  (let ((count (* 3 tris)))
    (list (new #j:Uint32Array (oget bytes "buffer") (oget bytes "byteOffset")
               count)
          ((oget bytes "subarray") (* 4 count)))))

(defun add-mesh-url (name layout url tris &optional box)
  "Fetch URL and upload what comes back as the mesh called NAME.

The upload happens when the bytes land and not when this returns, which is the
one difference from ADD-MESH and is why the frame loop drops a draw naming a
mesh it does not hold with a complaint rather than a crash: for a fetch's worth
of frames, it does not hold it yet."
  (fetch-bytes url
               (lambda (bytes)
                 (let ((parts (%split bytes tris)))
                   (%upload-mesh name layout (second parts) (first parts) box)
                   (say (concatenate 'string "mesh ok: " name))))
               (concatenate 'string "mesh/" name)))

(defun draw-mesh (name)
  "Draw the whole of the mesh called NAME as triangles.

INDICES ARE U32 ALWAYS. Sixteen bits ceilings a mesh at 65,535 vertices, which is
one 44 m floor of geometry, and past the ceiling the indices wrap: the mesh draws
garbage rather than failing, which is a day to find. Two extra bytes an index is
cheaper than two index paths and the bug that lives between them."
  (let ((mesh (mesh-named name)))
    (when mesh
      (let ((gl (context)))
        ((oget gl "bindVertexArray") (oget mesh "vao"))
        ((oget gl "drawElements") (constant :triangles) (oget mesh "count")
         (constant :unsigned-int) 0)))))

(defun add-instances (name layout data)
  "Upload DATA as the instance rows called NAME, to be read under LAYOUT.

THE ARRAY_BUFFER BINDING IS NOT VERTEX ARRAY STATE, BUT THE ATTRIBUTE POINTERS
ARE. That is the single easiest thing in this file to get wrong. Binding a buffer
to ARRAY_BUFFER touches nothing any VAO remembers; only vertexAttribPointer does,
and what it records is the buffer that was bound at the moment it was called. So
uploading here disturbs no mesh, and the pointers into these rows are stated in
DRAW-INSTANCED, where a vertex array is bound to catch them.

An existing buffer of the same name is REUSED and refilled, never deleted and
recreated. A vertex array whose pointers already name that buffer goes on naming
it and keeps working; delete it and those pointers refer to an object that no
longer exists, which draws nothing, reports nothing, and looks like a shader
fault.

DYNAMIC_DRAW and not STATIC_DRAW: instance rows are the thing that changes every
frame, while the vertices they are drawn against do not."
  (let* ((gl (context))
         (found (instances-named name))
         (rows (or found (new #j:Object)))
         (buffer (if found (oget rows "buffer") ((oget gl "createBuffer")))))
    ((oget gl "bindBuffer") (constant :array-buffer) buffer)
    (if (and found (eql (oget rows "bytes") (oget data "byteLength")))
        ((oget gl "bufferSubData") (constant :array-buffer) 0 data)
        ((oget gl "bufferData") (constant :array-buffer) data (constant :dynamic-draw)))
    (setf (oget rows "bytes") (oget data "byteLength")
          (oget rows "buffer") buffer
          (oget rows "layout") layout)
    (unless found
      (setf *instances* (cons (cons name rows) *instances*)))
    (setf (oget *instances-at* name) rows)
    name))

(defun drop-instances (name)
  "Delete the instance buffer called NAME.

For something that means it and nothing else. Any vertex array whose pointers
name this buffer is left naming a deleted object, which is the whole reason
ADD-INSTANCES replaces the contents and not the buffer."
  (let ((rows (instances-named name)))
    (when rows
      ((oget (context) "deleteBuffer") (oget rows "buffer"))
      (setf *instances* (remove name *instances* :key #'car :test #'string=))
      ((oget #j:Reflect "deleteProperty") *instances-at* (jsstring name))
      name)))

(defvar *reuse-instance-bindings* t)

(defun draw-instanced (name instance-name count)
  "Draw COUNT instance rows. A VAO retains its attribute pointers and divisors.
Only a different instance buffer or layout requires stating those pointers again;
refilling the same buffer preserves them. Each mesh owns this retained state."
  (let ((mesh (mesh-named name)) (rows (instances-named instance-name)))
    (when (and mesh rows (plusp count))
      (let ((gl (context)) (buffer (oget rows "buffer")) (layout (oget rows "layout")))
        ((oget gl "bindVertexArray") (oget mesh "vao"))
        (unless (and *reuse-instance-bindings*
                     (eq buffer (oget mesh "$instanceBuffer"))
                     (eq layout (oget mesh "$instanceLayout")))
          ((oget gl "bindBuffer") (constant :array-buffer) buffer)
          (%attribs layout (oget mesh "fields") 1)
          (setf (oget mesh "$instanceBuffer") buffer
                (oget mesh "$instanceLayout") layout))
        ((oget gl "drawElementsInstanced") (constant :triangles)
         (oget mesh "count") (constant :unsigned-int) 0 count)))))

(defun bind-nothing ()
  "Bind no vertex array at all.

+NULL+ AND NOT NIL. CL NIL reaches JS as the JSCL NIL object, which is an object,
so binding NIL binds something.

A fullscreen pass draws three vertices out of gl_VertexID with no buffer behind
them, and horror's present pass simply inherited whichever mesh vertex array
happened to be bound last. It got away with it because its shader reads no
attributes. That is luck and not design, and it stops being luck the first time
a present shader grows an attribute or a driver decides an enabled array with a
deleted buffer under it is worth an error."
  ((oget (context) "bindVertexArray") +null+))

(defvar *planes* nil
  "This frame's six clipping planes, or NIL when there is no camera yet.")

(define-kernel %box-visible (planes box)
  (dotimes (plane 6)
    (let* ((i (* plane 4))
           (a (aref planes i))
           (b (aref planes (+ i 1)))
           (c (aref planes (+ i 2)))
           (d (aref planes (+ i 3)))
           (x (aref box (if (> a 0) 3 0)))
           (y (aref box (if (> b 0) 4 1)))
           (z (aref box (if (> c 0) 5 2))))
      (when (< (+ (* a x) (* b y) (* c z) d) 0)
        (return 0))))
  (return 1))

(defun visible-p (mesh)
  "Whether MESH's own box might be inside this frame's frustum.

TRUE WHENEVER THERE IS NOTHING TO GO ON, which is every case that is not a plain
world-space mesh under a camera: no planes yet, or a mesh declared without a
box. A cull that guesses is a hole in the picture, and a hole is worse than the
draw it saved.

INSTANCED DRAWS ARE NOT ASKED. An instance layout puts the mesh somewhere its
own box does not describe -- the shared unit quad is at the origin and its rows
are all over the screen -- so testing those would cull the creature the moment it
walked away from nought. See %DRAWS-FOR, which asks only for the other arm.
The kernel uses the same positive vertex as SHARED/MATH:AABB-VISIBLE-P and
returns a number to avoid mixing JavaScript and Lisp booleans."
  (let ((box (mesh-box mesh)))
    (or (null *planes*)
        (null box)
        (plusp (%box-visible *planes* box)))))
