(defpackage #:lisp-graphics/gl/layout
  (:use #:cl)
  (:local-nicknames (#:d #:lisp-graphics/data)
                    (#:registry #:lisp-graphics/gl/registry))
  (:documentation "A row of bytes, described once and read by both images.

Stride and offsets are DERIVED here and travel on the wire, so the side writing
a buffer and the side telling the card how to read it cannot disagree. Both
codebases on disk got that wrong the other way: this engine writes the angle
scale and pi as literals in the client and imports neither, and horror-lge's
stride of fourteen is written down in three places with a test whose only job is
catching them drift apart -- and the comment describing it is already stale by
one attribute. A number nobody types cannot go stale.

The same declaration serves a vertex and an instance. A sprite's instance row is
four sixteen-bit numbers and a colour; a mesh's vertex row is a position, a
normal and a pair of texture coordinates; a rigged vertex adds four joints and
four weights. There is no second mechanism for the second case, which is what
keeps a 2D game a CASE of this engine rather than an exception to it.

FIELDS ARE ALIGNED TO THEIR OWN WIDTH and the stride to the widest of them.
vertexAttribPointer takes a byte offset and the card is entitled to refuse one
that is not a multiple of the type's size; padding here is cheaper than
discovering that on one driver.")
  (:export #:layout #:deflayout #:layouts #:named #:forget
           #:name #:fields #:stride
           #:field #:field-name #:field-components #:field-kind
           #:field-offset #:field-normalise #:field-integer #:field-blend
           #:field-of #:offset-of #:wire #:row-count
           #:+kinds+ #:kind-size #:kind-gl))
(in-package #:lisp-graphics/gl/layout)

(defvar *layouts* (d:table))

(defparameter +kinds+
  '((:f32 4 "FLOAT" nil)
    (:i8 1 "BYTE" t)
    (:u8 1 "UNSIGNED_BYTE" t)
    (:i16 2 "SHORT" t)
    (:u16 2 "UNSIGNED_SHORT" t)
    (:i32 4 "INT" t)
    (:u32 4 "UNSIGNED_INT" t))
  "Every kind a field may be, as (keyword bytes gl-enum integerp). A layout
naming one that is not here does not compile, which is the point of writing the
list down. The enum is a NAME and not a number: the client reads it once off the
context, because on a WebGL2RenderingContext these are prototype getters.")

(defun %kind (kind)
  (let ((found (assoc kind +kinds+)))
    (unless found
      (error "~s is not a field kind; it must be one of ~{~a~^ ~}"
             kind (mapcar #'first +kinds+)))
    found))

(defun kind-size (kind)
  (second (%kind kind)))

(defun kind-gl (kind)
  (third (%kind kind)))

(defun kind-integer-p (kind)
  (fourth (%kind kind)))

(defstruct (field (:constructor %field (name components kind offset normalise
                                        integer blend)))
  (name "" :type string)
  (components 1 :type fixnum)
  (kind :f32)
  (offset 0 :type fixnum)
  (normalise nil)
  (integer nil)
  (blend nil))

(defclass layout ()
  ((name :initarg :name :reader name)
   (fields :initarg :fields :reader fields)
   (stride :initarg :stride :reader stride))
  (:documentation "One row's shape. FIELDS are in declaration order with their
offsets already worked out, and STRIDE is what one row costs including the
padding that keeps the next one aligned."))

(defmethod print-object ((l layout) stream)
  (print-unreadable-object (l stream :type t)
    (format stream "~a ~d bytes, ~d fields"
            (name l) (stride l) (length (fields l)))))

(defun named (name)
  (d:at (d:all *layouts*) name))

(defun layouts ()
  (sort (d:vals (d:all *layouts*)) #'string< :key #'name))

(defun forget (name)
  "Drop the layout called NAME, and say so, because a client still holding it
would go on reading rows under a description nothing declares any more."
  (d:drop! *layouts* name)
  (registry:changed :layout name))

(defun %align (at to)
  (let ((over (mod at to)))
    (if (zerop over) at (+ at (- to over)))))

(defun %check (name field components kind normalise integer &optional blend)
  (unless (typep components '(integer 1 4))
    (error "field ~a of layout ~a asks for ~s components; a vertex attribute ~
            holds one to four"
           field name components))
  (when (and normalise (not (kind-integer-p kind)))
    (error "field ~a of layout ~a is ~s and normalised; normalising divides by ~
            the widest value of an integer type and means nothing for a float"
           field name kind))
  (when (and integer (not (kind-integer-p kind)))
    (error "field ~a of layout ~a is ~s and declared integer; a float attribute ~
            cannot be read by vertexAttribIPointer"
           field name kind))
  (unless (member blend '(nil :lerp :angle :id))
    (error "field ~a of layout ~a blends ~s; a field blends :lerp, :angle, names the row as :id, or not at all"
           field name blend))
  (when (and blend (not (eq kind :f32)))
    (error "field ~a of layout ~a is ~s and blended; only a float field is blended between arrivals"
           field name kind))
  (when (and integer normalise)
    (error "field ~a of layout ~a is both normalised and integer; normalising ~
            answers a float and reading it as an integer does not"
           field name)))

(defun %fields (name decls)
  (let ((at 0)
        (widest 1)
        (out '()))
    (dolist (decl decls (values (nreverse out) (%align at widest)))
      (destructuring-bind (fname components kind &key normalise integer blend) decl
        (let* ((text (string-downcase (string fname)))
               (size (kind-size kind)))
          (%check name text components kind normalise integer blend)
          (setf at (%align at size)
                widest (max widest size))
          (push (%field text components kind at (and normalise t)
                        (and integer t) blend)
                out)
          (incf at (* components size)))))))

(defun layout (name &rest decls)
  "Declare NAME as a row of DECLS, each written (field components kind) with an
optional :NORMALISE or :INTEGER.

Answers the name, as every registering function here does. Redeclaring replaces,
because a layout is a description and not a resource: what holds bytes is a mesh,
and a mesh names the layout it was written under.

The notification goes out after the KEEP! and not before, so a listener that
resends looks NAME up and finds the row it was just given rather than the one it
replaced."
  (unless decls
    (error "layout ~a declares no fields" name))
  (multiple-value-bind (fields stride) (%fields name decls)
    (d:keep! *layouts* name
             (make-instance 'layout :name name :fields fields :stride stride)))
  (registry:changed :layout name)
  name)

(defmacro deflayout (name &body decls)
  `(layout ,name ,@(mapcar (lambda (d) `',d) decls)))

(defun field-of (layout name)
  (find (string-downcase (string name)) (fields layout)
        :key #'field-name :test #'string=))

(defun offset-of (layout name)
  (let ((found (field-of layout name)))
    (unless found
      (error "layout ~a has no field ~a; it has ~{~a~^ ~}"
             (name layout) name (mapcar #'field-name (fields layout))))
    (field-offset found)))

(defun row-count (layout bytes)
  "How many rows BYTES of buffer hold under LAYOUT, or an error saying by how
much it does not divide.

The check a mesh would otherwise fail at silently: a buffer whose length is not a
whole number of rows draws its last row out of whatever follows it."
  (multiple-value-bind (rows over) (floor bytes (stride layout))
    (unless (zerop over)
      (error "~d bytes is not a whole number of ~a rows; the stride is ~d and ~
              ~d bytes are left over"
             bytes (name layout) (stride layout) over))
    rows))

(defun %field-table (f index)
  (let ((table (make-hash-table :test 'equal)))
    (setf (gethash "name" table) (field-name f)
          (gethash "location" table) index
          (gethash "components" table) (field-components f)
          (gethash "type" table) (kind-gl (field-kind f))
          (gethash "offset" table) (field-offset f)
          (gethash "normalise" table) (field-normalise f)
          (gethash "integer" table) (field-integer f)
          (gethash "blend" table) (and (field-blend f) (string-downcase (field-blend f))))
    table))

(defun wire (name)
  "LAYOUT as the client will be told about it.

LOCATION is the field's index in declaration order, which is what binds a
declaration to a layout(location=N) in the shader. Nothing calls
getAttribLocation on either side: a name looked up at link time is a name that
can be optimised out, and an attribute that silently resolves to nothing reads
garbage from wherever the previous one left the pointer."
  (let* ((l (or (named name) (error "no layout named ~a is declared" name)))
         (table (make-hash-table :test 'equal)))
    (setf (gethash "name" table) (name l)
          (gethash "stride" table) (stride l)
          (gethash "fields" table)
          (coerce (loop :for f :in (fields l)
                        :for i :from 0
                        :collect (%field-table f i))
                  'vector))
    table))
