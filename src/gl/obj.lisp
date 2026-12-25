(defpackage #:lisp-graphics/gl/obj
  (:use #:cl)
  (:local-nicknames (#:blob #:lisp-graphics/wire/blob)
                    (#:layout #:lisp-graphics/gl/layout)
                    (#:geometry #:lisp-graphics/gl/mesh))
  (:documentation "Wavefront OBJ, read off disk into a declared layout.

GLTF IS THE REAL ANSWER AND IS NOT ATTEMPTED HERE. A modern asset is glTF: it
carries materials, skins, animation and a scene graph, in binary, with the
buffer views already shaped the way a card wants them. This file is a stub on
purpose. Every mesh this engine has ever drawn was generated in the image --
examples/stage builds its cube and its rigged arm as octets by hand, and
horror-lge generates an entire world and loads nothing at runtime -- and that is
the intended shape. What was missing was any proof that the mesh path takes
geometry the image did not make. OBJ is text, needs no dependency and is about a
hundred lines, so it is what that proof is written in. It is not a content
pipeline and should not grow into one.

WHAT IS READ IS V, VN, VT AND F, AND EVERYTHING ELSE IS IGNORED. Materials
(mtllib, usemtl), groups (g, o), smoothing (s), free-form surfaces (vp, cstype,
curv, surf and the rest), lines and points (l, p) are all read past without
complaint, and so is any other keyword. They are named here so that ignoring
them is a documented decision rather than a silent drop: a mesh loaded through
this reader has one material, no groups, and whatever normals the file wrote
down. A MALFORMED V, VN, VT OR F IS A DIFFERENT THING AND IS AN ERROR -- three
numbers that are not three numbers, or a face index past the end, stops the
load rather than becoming a vertex nobody meant.

A VERTEX IS A TRIPLE OF INDICES AND NOT A POSITION. OBJ indexes each attribute
separately and from one, so f 1/1/1 2/2/2 names position 1 with normal 1, and
the same position appearing under a second normal is a second vertex. Dedup is
by the whole triple. Deduping by position instead would average the two normals
and smooth a shape that should have hard edges, which is exactly the property
horror-lge's baker says it deliberately preserves: per-face vertices are what
let two walls meeting at a corner keep a hard edge, and that is the look.

NEGATIVE INDICES ARE HANDLED AND ARE RELATIVE TO THE END. -1 is the last v, vn
or vt written down before that face, counted separately per attribute, exactly
as the format says. 0 is not an index in either direction and is refused.

N-GONS ARE FAN-TRIANGULATED from the face's first vertex, which is right for the
convex faces a modeller exports and is wrong for a concave one. A concave n-gon
comes out with triangles outside it, so triangulate before exporting if that
matters.

THE LAYOUT IS THE ONLY DESCRIPTION OF THE ROW, as it is everywhere else in this
engine. A layout asking for a field this reader cannot fill -- joints, weights,
a colour -- is an error at load naming the field, and so is one asking for
normals or texture coordinates the file does not carry. The alternative is a
buffer of zeroes, which draws a shape lit from nowhere and says nothing about
why.")
  (:export #:obj-mesh #:obj-blobs #:+sources+))
(in-package #:lisp-graphics/gl/obj)

(defparameter +sources+
  '(("pos" :position 3)
    ("position" :position 3)
    ("normal" :normal 3)
    ("uv" :uv 2)
    ("texcoord" :uv 2))
  "The layout field names this reader knows how to fill, what fills them, and
how many components each is. A layout naming anything else is refused by name.")

(defun %spacep (c)
  (member c '(#\Space #\Tab #\Return #\Page)))

(defun %tokens (line)
  (let ((out '()) (at 0) (n (length line)))
    (loop
      (loop :while (and (< at n) (%spacep (char line at))) :do (incf at))
      (when (>= at n) (return (nreverse out)))
      (let ((from at))
        (loop :while (and (< at n) (not (%spacep (char line at)))) :do (incf at))
        (push (subseq line from at) out)))))

(defun %digits (token at)
  "The number the digits at AT spell, how many there were, and where they end."
  (let ((value 0) (count 0) (n (length token)))
    (loop :while (and (< at n) (digit-char-p (char token at)))
          :do (setf value (+ (* 10 value) (digit-char-p (char token at))))
              (incf count)
              (incf at))
    (values value count at)))

(defun %signed (token at)
  (if (and (< at (length token)) (find (char token at) "+-"))
      (values (if (char= #\- (char token at)) -1 1) (1+ at))
      (values 1 at)))

(defun %float (token where)
  "TOKEN as a single-float, or an error saying where it was not one.

Written out rather than handed to READ-FROM-STRING. The reader would intern a
symbol for every word it was given, evaluate a #. if the file had one, and
answer a double for 1.0d0 -- three behaviours a mesh file has no business
reaching. The digits are accumulated as an integer and scaled by an exact power
of ten, so nothing is rounded twice on the way in."
  (let ((n (length token)) (value 0) (scale 0) (seen 0) (at 0) (sign 1))
    (multiple-value-setq (sign at) (%signed token at))
    (multiple-value-bind (whole count next) (%digits token at)
      (setf value whole seen count at next))
    (when (and (< at n) (char= #\. (char token at)))
      (multiple-value-bind (frac count next) (%digits token (1+ at))
        (setf value (+ (* value (expt 10 count)) frac)
              scale (- count)
              seen (+ seen count)
              at next)))
    (when (and (< at n) (find (char token at) "eE"))
      (multiple-value-bind (esign after) (%signed token (1+ at))
        (multiple-value-bind (e count next) (%digits token after)
          (when (zerop count)
            (error "~a: ~s is not a number" where token))
          (setf scale (+ scale (* esign e)) at next))))
    (when (or (zerop seen) (< at n))
      (error "~a: ~s is not a number" where token))
    (float (* sign value (expt 10 scale)) 1.0)))

(defun %int (token where)
  (let ((n (length token)) (at 0) (sign 1))
    (multiple-value-setq (sign at) (%signed token at))
    (multiple-value-bind (value count next) (%digits token at)
      (unless (and (plusp count) (= next n))
        (error "~a: ~s is not an index" where token))
      (* sign value))))

(defun %floats ()
  (make-array 0 :element-type 'single-float :adjustable t :fill-pointer 0))

(defstruct (obj (:constructor %obj ()))
  (positions (%floats) :type vector)
  (normals (%floats) :type vector)
  (uvs (%floats) :type vector)
  (faces '() :type list))

(defun %push-all (out values)
  (dolist (x values out) (vector-push-extend x out)))

(defun %numbers (tokens least where)
  "The first LEAST of TOKENS as floats. Extras are ignored: a v may carry a w
or a vertex colour and a vt a depth, and neither reaches a vertex here."
  (unless (>= (length tokens) least)
    (error "~a: ~d numbers, and this line wants ~d"
           where (length tokens) least))
  (loop :for token :in tokens :repeat least :collect (%float token where)))

(defun %resolve (raw count what where)
  (let ((at (cond ((plusp raw) (1- raw))
                  ((minusp raw) (+ count raw))
                  (t (error "~a: 0 is not a ~a index; OBJ counts from one"
                            where what)))))
    (unless (< -1 at count)
      (error "~a: ~a index ~d, and this file has written down ~d"
             where what raw count))
    at))

(defun %parts (token)
  (let ((out '()) (from 0))
    (dotimes (i (length token))
      (when (char= #\/ (char token i))
        (push (subseq token from i) out)
        (setf from (1+ i))))
    (nreverse (cons (subseq token from) out))))

(defun %held (parts i)
  (let ((text (nth i parts)))
    (and text (plusp (length text)) text)))

(defun %reference (token where data)
  "One face vertex as (position normal texture), zero-based, either of the last
two NIL where the file left it out."
  (let ((parts (%parts token)))
    (when (or (> (length parts) 3) (null (%held parts 0)))
      (error "~a: ~s is not a face vertex; one is v, v/vt, v//vn or v/vt/vn"
             where token))
    (list (%resolve (%int (%held parts 0) where)
                    (floor (length (obj-positions data)) 3) "vertex" where)
          (let ((vn (%held parts 2)))
            (and vn (%resolve (%int vn where)
                              (floor (length (obj-normals data)) 3)
                              "normal" where)))
          (let ((vt (%held parts 1)))
            (and vt (%resolve (%int vt where)
                              (floor (length (obj-uvs data)) 2)
                              "texture" where))))))

(defun %face (data tokens where)
  (unless (>= (length tokens) 3)
    (error "~a: a face of ~d vertices, and a face is three or more"
           where (length tokens)))
  (push (loop :for token :in tokens :collect (%reference token where data))
        (obj-faces data)))

(defun %line (data tokens where)
  (let ((key (first tokens)) (rest (rest tokens)))
    (cond ((null key) nil)
          ((string= "v" key)
           (%push-all (obj-positions data) (%numbers rest 3 where)))
          ((string= "vn" key)
           (%push-all (obj-normals data) (%numbers rest 3 where)))
          ((string= "vt" key)
           (%push-all (obj-uvs data) (%numbers rest 2 where)))
          ((string= "f" key) (%face data rest where))
          (t nil))))

(defun %read (path)
  (let ((data (%obj)))
    (flet ((parse (in name)
             (loop for line = (read-line in nil) for number from 1 while line do
               (%line data (%tokens line) (format nil "line ~D of ~A" number name)))))
      (cond ((streamp path) (parse path "OBJ stream"))
            ((probe-file path)
             (with-open-file (in path :external-format :latin-1) (parse in (file-namestring path))))
            (t (error "there is no OBJ file at ~a" path))))
    (setf (obj-faces data) (nreverse (obj-faces data)))
    data))

(defun %slot (l field)
  (let* ((name (layout:field-name field))
         (known (assoc name +sources+ :test #'string=)))
    (unless known
      (error "layout ~a asks for a field called ~a, and a Wavefront OBJ has ~
              nothing to fill it with: it carries positions, normals and ~
              texture coordinates, under the names ~{~a~^ ~}. Loading one ~
              under this layout would write zeroes into ~a and say nothing"
             (layout:name l) name (mapcar #'first +sources+) name))
    (unless (eq :f32 (layout:field-kind field))
      (error "field ~a of layout ~a is ~s, and an OBJ carries decimal numbers ~
              this reader packs as :F32"
             name (layout:name l) (layout:field-kind field)))
    (unless (= (third known) (layout:field-components field))
      (error "field ~a of layout ~a asks for ~d components and a ~(~a~) is ~d"
             name (layout:name l) (layout:field-components field)
             (second known) (third known)))
    (list (second known) (third known) (layout:field-offset field) name)))

(defun %plan (l)
  (sort (mapcar (lambda (f) (%slot l f)) (layout:fields l)) #'< :key #'third))

(defun %wanted (plan data l path)
  "Refuse a layout the file cannot fill, by the name of the field that cannot
be filled."
  (unless (find :position plan :key #'first)
    (error "layout ~a has no position field, so there is nowhere to put a ~
            vertex of ~a and nothing to take a bounding box from"
           (layout:name l) path))
  (dolist (slot plan)
    (destructuring-bind (source components offset name) slot
      (declare (ignore components offset))
      (when (and (eq :normal source) (zerop (length (obj-normals data))))
        (error "layout ~a asks for a field called ~a and ~a writes down no vn ~
                line, so there are no normals to fill it with"
               (layout:name l) name path))
      (when (and (eq :uv source) (zerop (length (obj-uvs data))))
        (error "layout ~a asks for a field called ~a and ~a writes down no vt ~
                line, so there are no texture coordinates to fill it with"
               (layout:name l) name path)))))

(defun %component (data source name ref i)
  (let ((at (ecase source
              (:position (first ref))
              (:normal (second ref))
              (:uv (third ref)))))
    (unless at
      (error "a face vertex names no ~(~a~), and the layout's field ~a wants ~
              one. A face has to be written v/vt/vn wherever the row it fills ~
              carries that attribute"
             source name))
    (ecase source
      (:position (aref (obj-positions data) (+ (* 3 at) i)))
      (:normal (aref (obj-normals data) (+ (* 3 at) i)))
      (:uv (aref (obj-uvs data) (+ (* 2 at) i))))))

(defun %pad (out start to)
  (loop :while (< (- (fill-pointer out) start) to)
        :do (vector-push-extend 0 out)))

(defun %row (out plan data ref stride)
  "One vertex, at the offsets the layout derived, padded to its stride.

The gaps are written rather than assumed. A layout aligns every field to its own
width and the row to the widest of them, so a row packed field after field lands
its later fields wherever the earlier ones happened to end."
  (let ((start (fill-pointer out)))
    (dolist (slot plan)
      (destructuring-bind (source components offset name) slot
        (%pad out start offset)
        (dotimes (i components)
          (blob:f32-into out (%component data source name ref i)))))
    (%pad out start stride)))

(defun %stretch (box positions at)
  (let ((x (aref positions (* 3 at)))
        (y (aref positions (+ (* 3 at) 1)))
        (z (aref positions (+ (* 3 at) 2))))
    (if (null box)
        (vector x y z x y z)
        (progn
          (setf (aref box 0) (min (aref box 0) x)
                (aref box 1) (min (aref box 1) y)
                (aref box 2) (min (aref box 2) z)
                (aref box 3) (max (aref box 3) x)
                (aref box 4) (max (aref box 4) y)
                (aref box 5) (max (aref box 5) z))
          box))))

(defun %emit (data plan l)
  (let ((verts (make-array 0 :element-type '(unsigned-byte 8)
                             :adjustable t :fill-pointer 0))
        (indices (make-array 0 :element-type '(unsigned-byte 32)
                               :adjustable t :fill-pointer 0))
        (seen (make-hash-table :test 'equal))
        (stride (layout:stride l))
        (box nil)
        (count 0))
    (labels ((index-of (ref)
               (multiple-value-bind (had found) (gethash ref seen)
                 (if found
                     had
                     (let ((at count))
                       (%row verts plan data ref stride)
                       (setf box (%stretch box (obj-positions data) (first ref))
                             (gethash ref seen) at
                             count (1+ count))
                       at)))))
      (dolist (face (obj-faces data))
        (let ((corners (mapcar #'index-of face)))
          (loop :for i :from 1 :below (1- (length corners))
                :do (vector-push-extend (first corners) indices)
                    (vector-push-extend (nth i corners) indices)
                    (vector-push-extend (nth (1+ i) corners) indices)))))
    (values (coerce verts '(simple-array (unsigned-byte 8) (*)))
            (coerce indices '(simple-array (unsigned-byte 32) (*)))
            box
            (floor (length indices) 3))))

(defun obj-blobs (path &key layout)
  "The OBJ from PATH or an open character stream as a vertex blob, an index blob, a bounding box and a
triangle count, packed under the declared layout called LAYOUT.

Four values, in the order GEOMETRY:MESH wants them, so that a game that would
rather build the mesh itself has everything and nothing has to be recomputed."
  (let ((l (or (layout:named layout)
               (error "no layout named ~a is declared, and a vertex row this ~
                       reader packs has no other description"
                      layout)))
        (data (%read path)))
    (let ((plan (%plan l)))
      (%wanted plan data l path)
      (when (zerop (length (obj-positions data)))
        (error "~a writes down no v line, so it holds no geometry" path))
      (when (null (obj-faces data))
        (error "~a writes down no f line, so it holds no triangles" path))
      (%emit data plan l))))

(defun obj-mesh (path &key layout name)
  "Declare the OBJ at PATH as a mesh under the declared layout called LAYOUT,
called NAME or else called after the file. Supply NAME for a character stream.

Answers the name, as every registering function in this engine does. The three
checks GEOMETRY:MESH makes are made here too, because it is the one that makes
them: a foreign file is exactly the case where a vertex count and an index
count were worked out by something nobody in this image wrote."
  (multiple-value-bind (verts indices bounds) (obj-blobs path :layout layout)
    (geometry:mesh (or name (and (not (streamp path)) (pathname-name path)) (error "An OBJ stream needs a mesh name"))
                   :layout layout :verts verts :indices indices
                   :bounds bounds)))
