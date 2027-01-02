(defpackage #:lisp-graphics/geometry
  (:use #:cl)
  (:local-nicknames (#:layout #:lisp-graphics/gl/layout) (#:model #:lisp-graphics/model)
                    (#:render #:lisp-graphics/render) (#:math #:lisp-graphics/shared/math)
                    (#:impl #:lisp-graphics/implementation))
  (:documentation "Pack indexed triangles and inspect the same local geometry in a retained frame.")
  (:export #:indexed-mesh #:mesh #:part-mesh #:bounds #:vertices #:indices #:vertex-count
           #:triangle-count #:submit #:surface #:instance-pose))
(in-package #:lisp-graphics/geometry)

(defclass mesh ()
  ((layout :initarg :layout :reader mesh-layout)
   (vertices :initarg :vertices :reader vertices)
   (indices :initarg :indices :reader indices)
   (positions :initarg :positions :reader positions)
   (bounds :initarg :bounds :reader bounds)
   (part :initarg :part :reader part :initform nil))
  (:documentation "A local mesh before registration. Treat its buffers as immutable."))

(setf (documentation 'vertices 'function) "Read-only little-endian vertex octets, including layout padding."
      (documentation 'indices 'function) "Read-only vector of U32 vertex indices in submitted triangle order."
      (documentation 'bounds 'function) "Measured read-only local (min-x min-y min-z max-x max-y max-z).")

(defun vertex-count (mesh)
  "Number of distinct packed vertices, including separate seam attributes."
  (/ (length (positions mesh)) 3))

(defun triangle-count (mesh)
  "Number of triangles in the index buffer."
  (/ (length (indices mesh)) 3))

(defun declared (name)
  (or (layout:named name) (error "Declare layout ~S first" name)))

(defun field (layout name)
  (or (layout:field-of layout name) (error "No ~A field in layout ~S" name (layout:name layout))))

(defun xyz-field (layout name)
  (let ((field (field layout name)))
    (unless (and (eq :f32 (layout:field-kind field)) (= 3 (layout:field-components field)))
      (error "Layout ~A needs three :F32 components in ~A" (layout:name layout) name))
    field))

(defun bits (value kind size)
  (cond ((eq kind :f32)
         (let ((number (float value 1f0)))
           (when (or (impl:float-nan-p number) (impl:float-infinity-p number))
             (error "Expected a finite vertex component"))
           (lisp-graphics/wire/blob:single-bits number)))
        ((typep value (list (if (member kind '(:i8 :i16 :i32)) 'signed-byte 'unsigned-byte) (* 8 size))) value)
        (t (error "~S is outside ~S" value kind))))

(defun pack-row (layout row)
  (let ((bytes (make-array (layout:stride layout) :element-type '(unsigned-byte 8) :initial-element 0))
        (values (coerce row 'list)))
    (dolist (field (layout:fields layout))
      (let* ((kind (layout:field-kind field)) (size (layout:kind-size kind))
             (offset (layout:field-offset field)))
        (dotimes (i (layout:field-components field))
          (unless values (error "Missing ~A component ~D" (layout:field-name field) i))
          (let ((bits (bits (pop values) kind size)))
            (dotimes (k size)
              (setf (aref bytes (+ offset (* i size) k)) (ldb (byte 8 (* k 8)) bits)))))))
    (when values (error "Extra components for layout ~A" (layout:name layout)))
    bytes))

(defun xyz (bytes offset)
  (map 'vector
       (lambda (i)
         (let ((bits (loop for k below 4 sum (ash (aref bytes (+ offset (* i 4) k)) (* 8 k)))))
           (when (= #xff (ldb (byte 8 23) bits)) (error "Non-finite XYZ in packed geometry"))
           (impl:make-single-float (if (logbitp 31 bits) (- bits #x100000000) bits))))
       '(0 1 2)))

(defun indexed-mesh (layout rows &key (position :pos) part)
  "Build a local MESH from one flat component sequence per corner in ROWS.
Supply complete triangles in order. LAYOUT names a declared render layout,
POSITION names its XYZ float field. Use raw integers for normalized fields.
Only identical packed rows share a vertex. Optional PART supplies matching
document face numbers to SURFACE for inspection."
  (let* ((decl (declared layout)) (stride (layout:stride decl))
         (offset (layout:field-offset (xyz-field decl position))) (n (length rows))
         (known (make-hash-table :test 'equalp)) (box (make-array 6))
         (buffer (make-array (* n stride) :element-type '(unsigned-byte 8)))
         (points (make-array (* n 3) :element-type 'single-float))
         (indices (make-array n :element-type '(unsigned-byte 32))) (corner 0))
    (unless (and (plusp n) (zerop (mod n 3)) (or (null part) (= n (* 3 (length (model:faces part))))))
      (error "Expected complete triangles matching the supplied part"))
    (flet ((insert (row)
             (let* ((index (hash-table-count known)) (point (xyz row offset)))
               (dotimes (i 3)
                 (let ((v (aref point i)))
                   (when (or (zerop index) (< v (aref box i))) (setf (aref box i) v))
                   (when (or (zerop index) (> v (aref box (+ 3 i)))) (setf (aref box (+ 3 i)) v))))
               (replace buffer row :start1 (* stride index))
               (replace points point :start1 (* 3 index))
               (setf (gethash row known) index))))
      (map nil (lambda (values)
                 (let ((row (pack-row decl values)))
                   (setf (aref indices corner) (or (gethash row known) (insert row)))
                   (incf corner))) rows))
    (let ((count (hash-table-count known)))
      (make-instance 'mesh :layout decl :part part :indices indices :bounds (coerce box 'list)
                     :positions (subseq points 0 (* 3 count)) :vertices (subseq buffer 0 (* stride count))))))

(defun part-mesh (part layout)
  "Build a local mesh for a jointed model PART. LAYOUT must declare
(pos 3 :f32) then (tint 4 :u8), with RGB followed by the surface byte."
  (let* ((decl (declared layout)) (pos (xyz-field decl :pos)) (tint (field decl :tint)))
    (unless (and (equal (layout:fields decl) (list pos tint))
                 (= 4 (layout:field-components tint)) (eq :u8 (layout:field-kind tint)))
      (error "Expected POS as three floats and TINT as four bytes")))
  (indexed-mesh layout
                (loop for (x y z color surface) in (model:points part)
                      collect (list x y z (ldb (byte 8 16) color) (ldb (byte 8 8) color) (ldb (byte 8 0) color) surface))
                :part part))

(defun submit (name mesh &key (bounds (bounds mesh)))
  "Register MESH under NAME through RENDER:MESH. BOUNDS may enclose additional
positions for deformed or instanced geometry. Return NAME."
  (let ((layout (mesh-layout mesh)))
    (unless (equalp (layout:fields layout) (layout:fields (declared (layout:name layout))))
      (error "Rebuild ~A after changing its layout" name))
    (unless (and (= (length bounds) 6)
                 (loop for x across (coerce bounds 'vector) for v in (bounds mesh) for i from 0
                       always (if (< i 3) (<= x v) (>= x v))))
      (error "Bounds must contain all vertices of ~A" name))
    (render:mesh name :layout (layout:name layout) :verts (vertices mesh) :indices (indices mesh) :bounds bounds)))

(defun pose (layout data row)
  (let ((offset (* (layout:stride layout) row)))
    (flet ((read-field (key) (xyz data (+ offset (layout:field-offset (xyz-field layout key))))))
      (let ((at (read-field :at)) (size (read-field :size)) (turn (read-field :turn)))
        (math:m4mul* (math:m4translation (aref at 0) (aref at 1) (aref at 2))
                     (math:m4rotation-y (aref turn 1)) (math:m4rotation-x (aref turn 0))
                     (math:m4rotation-z (aref turn 2)) (math:m4scaling (aref size 0) (aref size 1) (aref size 2)))))))

(defun instance-pose (layout data row)
  "Return the matrix for zero-based ROW of octets DATA in named LAYOUT.
Scale by SIZE, rotate about Z, X and Y by TURN radians, then translate by AT.
These three fields must be XYZ float triples. Extra fields are allowed."
  (check-type data (vector (unsigned-byte 8)))
  (let ((decl (declared layout)))
    (unless (and (typep row '(integer 0 *)) (< row (layout:row-count decl (length data))))
      (error "No instance row ~S in layout ~A" row layout))
    (pose decl data row)))

(defun surface (resource mesh draw &key revision transform deform)
  "Return RESOURCE, a lazy instance function and metadata for RENDER:DRAW-SURFACE.
By default use INSTANCE-POSE for instanced draws and identity otherwise.
TRANSFORM may supply a matrix by instance index. DEFORM receives a fresh local
XYZ vector, vertex index and instance index, returning XYZ before the matrix.
Callbacks must capture immutable frame data. REVISION identifies the resource
version rendered. The function returns world points and read-only indices."
  (let* ((part (part mesh)) (points (positions mesh)) (count (or (render:draw-instances draw) 1))
         (layout (and (not transform) (render:draw-layout draw) (declared (render:draw-layout draw))))
         (bytes (when layout (render:draw-data draw))))
    (values resource
            (lambda (row)
              (unless (and (integerp row) (<= 0 row) (< row count)) (error "No instance ~S" row))
              (let ((matrix (cond (transform (funcall transform row)) (layout (pose layout bytes row)) (t (math:m4identity))))
                    (out (make-array (length points) :element-type 'single-float)))
                (loop for i below (length points) by 3 for vertex from 0
                      for local = (math:v3 (aref points i) (aref points (+ i 1)) (aref points (+ i 2)))
                      for point = (math:m4transform-point matrix (if deform (funcall deform local vertex row) local))
                      do (dotimes (k 3) (setf (aref out (+ i k)) (float (aref point k) 1f0))))
                (values out (indices mesh))))
            (list :part (when part (model:name part)) :faces (when part (model:faces part)) :revision revision))))
