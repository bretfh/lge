(require :asdf)
(asdf:load-system :lisp-graphics/browser)

(defpackage #:lisp-graphics/test/obj
  (:use #:cl)
  (:local-nicknames (#:layout #:lisp-graphics/gl/layout)
                    (#:geometry #:lisp-graphics/gl/mesh)
                    (#:obj #:lisp-graphics/gl/obj)))
(in-package #:lisp-graphics/test/obj)

(defvar *checks* 0)
(defvar *failures* 0)

(defun fail (fmt &rest args)
  (incf *failures*)
  (format *error-output* "~&FAIL  ~?~%" fmt args))

(defmacro check (name form)
  `(progn (incf *checks*)
          (handler-case (unless ,form (fail "~a" ,name))
            (error (e) (fail "~a~%      ~a" ,name e)))))

(defun root ()
  (asdf:system-source-directory :lisp-graphics))

(defun fixture ()
  (merge-pathnames "test/cube.obj" (root)))

(defun refused (thunk)
  "Whether THUNK signalled, and what it said, as two values."
  (handler-case (progn (funcall thunk) (values nil ""))
    (error (e) (values t (princ-to-string e)))))

(defun complains-about (word thunk)
  "Whether THUNK was refused with WORD in the complaint. Refusing is half of
it; naming the field that could not be filled is the other half, and a message
that only says 'no' sends the reader back to the layout to guess."
  (multiple-value-bind (stopped said) (refused thunk)
    (and stopped (search word said))))

(defun scratch (text)
  "TEXT as an OBJ file beside this one, for the cases a fixture cannot be."
  (let ((path (merge-pathnames "test/scratch.obj" (root))))
    (with-open-file (out path :direction :output :if-exists :supersede)
      (write-string text out))
    path))

(defmacro with-scratch ((var text) &body body)
  `(let ((,var (scratch ,text)))
     (unwind-protect (progn ,@body)
       (when (probe-file ,var) (delete-file ,var)))))

(defun f32-at (bytes at)
  (let ((bits (logior (aref bytes at)
                      (ash (aref bytes (+ at 1)) 8)
                      (ash (aref bytes (+ at 2)) 16)
                      (ash (aref bytes (+ at 3)) 24))))
    (sb-kernel:make-single-float
     (if (>= bits #x80000000) (- bits #x100000000) bits))))

(defun row-floats (bytes row stride)
  (loop :for i :below (floor stride 4)
        :collect (f32-at bytes (+ (* row stride) (* i 4)))))

;;; The layouts every check below loads under. "check-obj" is the ordinary
;;; one: position, normal, texture coordinate, three f32 fields and a stride of
;;; thirty two.

(layout:deflayout "check-obj"
  (pos 3 :f32) (normal 3 :f32) (uv 2 :f32))

(layout:deflayout "check-obj-flipped"
  (normal 3 :f32) (pos 3 :f32))

(layout:deflayout "check-obj-plain"
  (pos 3 :f32))

(layout:deflayout "check-obj-rigged"
  (pos 3 :f32) (joints 4 :u8 :integer t) (weights 4 :u8 :normalise t))

(layout:deflayout "check-obj-narrow"
  (pos 2 :f32))

;;; Worked out by hand from test/cube.obj before any of this ran:
;;;
;;;   8 v lines, 6 vn lines, 4 vt lines, 6 f lines of four vertices each.
;;;   Every f names one vn for all four of its corners, and no two faces share
;;;   a vn, so no v/vt/vn triple appears twice: 6 faces x 4 corners = 24
;;;   distinct triples, and therefore 24 VERTICES out of 8 positions.
;;;   A quad fans to 2 triangles, so 6 quads are 12 TRIANGLES and 36 INDICES.
;;;   The row is 3+3+2 floats = 32 bytes, so the vertex blob is 24 x 32 = 768
;;;   BYTES and the index blob is 36 entries.
;;;   The corners run -1..1 on x and z and 0..2 on y, so the BOX is
;;;   -1 0 -1 1 2 1.

(defparameter +vertices+ 24)
(defparameter +indices+ 36)
(defparameter +tris+ 12)
(defparameter +stride+ 32)
(defparameter +bytes+ 768)
(defparameter +box+ '(-1.0 0.0 -1.0 1.0 2.0 1.0))

(multiple-value-bind (verts indices box tris)
    (obj:obj-blobs (fixture) :layout "check-obj")

  (check "the cube fixture gives the vertex count worked out by hand"
         (= +vertices+ (floor (length verts) +stride+)))

  (check "the vertex blob is that many rows of the layout's stride"
         (and (= +bytes+ (length verts))
              (= +stride+ (layout:stride (layout:named "check-obj")))
              (= +vertices+ (layout:row-count (layout:named "check-obj")
                                              (length verts)))))

  (check "the cube fixture gives the index count worked out by hand"
         (and (= +indices+ (length indices))
              (= +tris+ tris)))

  (check "every index points at a vertex that is there"
         (every (lambda (i) (< -1 i +vertices+)) (coerce indices 'list)))

  (check "the bounding box is the fixture's own corners"
         (equal +box+ (coerce box 'list)))

  (check "eight positions become twenty four vertices, a corner having three
normals"
         (let ((positions '()) (normals '()))
           (dotimes (row +vertices+)
             (let ((floats (row-floats verts row +stride+)))
               (pushnew (subseq floats 0 3) positions :test #'equal)
               (pushnew (subseq floats 3 6) normals :test #'equal)))
           (and (= 8 (length positions))
                (= 6 (length normals))
                (= +vertices+ (* (length normals) 4)))))

  (check "the row is packed in the layout's order and not the file's"
         (equal '(1.0 0.0 -1.0 0.0 0.0 -1.0 0.0 0.0)
                (row-floats verts 0 +stride+))))

(check "the same position under two normals is two vertices and not one"
       (with-scratch (path "v 0.0 0.0 0.0
v 1.0 0.0 0.0
v 0.0 1.0 0.0
vn 0.0 0.0 1.0
vn 0.0 0.0 -1.0
f 1//1 2//1 3//1
f 1//2 2//2 3//2
")
         (multiple-value-bind (verts indices box tris)
             (obj:obj-blobs path :layout "check-obj-flipped")
           (declare (ignore box))
           (and (= 6 (floor (length verts) 24))
                (= 6 (length indices))
                (= 2 tris)))))

(check "the same triple twice over is one vertex"
       (with-scratch (path "v 0.0 0.0 0.0
v 1.0 0.0 0.0
v 0.0 1.0 0.0
v 1.0 1.0 0.0
vn 0.0 0.0 1.0
f 1//1 2//1 3//1
f 2//1 4//1 3//1
")
         (multiple-value-bind (verts indices) (obj:obj-blobs path :layout "check-obj-flipped")
           (and (= 4 (floor (length verts) 24))
                (= 6 (length indices))))))

(check "a five sided face fans to three triangles"
       (with-scratch (path "v 0.0 0.0 0.0
v 1.0 0.0 0.0
v 1.5 1.0 0.0
v 0.5 1.8 0.0
v -0.5 1.0 0.0
f 1 2 3 4 5
")
         (multiple-value-bind (verts indices box tris)
             (obj:obj-blobs path :layout "check-obj-plain")
           (declare (ignore box))
           (and (= 5 (floor (length verts) 12))
                (= 9 (length indices))
                (= 3 tris)
                (equalp #(0 1 2 0 2 3 0 3 4) (coerce indices 'vector))))))

(check "a six sided face fans to four triangles"
       (with-scratch (path "v 0.0 0.0 0.0
v 1.0 0.0 0.0
v 2.0 1.0 0.0
v 1.5 2.0 0.0
v 0.5 2.0 0.0
v -0.5 1.0 0.0
f 1 2 3 4 5 6
")
         (= 4 (nth-value 3 (obj:obj-blobs path :layout "check-obj-plain")))))

(check "a negative index counts back from the end"
       (with-scratch (path "v 0.0 0.0 0.0
v 1.0 0.0 0.0
v 0.0 1.0 0.0
f -3 -2 -1
")
         (multiple-value-bind (verts indices) (obj:obj-blobs path :layout "check-obj-plain")
           (and (= 3 (floor (length verts) 12))
                (= 3 (length indices))
                (equal '(0.0 0.0 0.0) (row-floats verts 0 12))
                (equal '(0.0 1.0 0.0) (row-floats verts 2 12))))))

(check "a negative index counts what was written down before the face, not after"
       (with-scratch (path "v 0.0 0.0 0.0
v 1.0 0.0 0.0
v 0.0 1.0 0.0
f -1 -2 -3
v 9.0 9.0 9.0
")
         (equal '(0.0 1.0 0.0)
                (row-floats (obj:obj-blobs path :layout "check-obj-plain") 0 12))))

(check "a zero index is refused, because OBJ counts from one"
       (complains-about "0"
                        (lambda ()
                          (with-scratch (path "v 0.0 0.0 0.0
v 1.0 0.0 0.0
v 0.0 1.0 0.0
f 0 1 2
")
                            (obj:obj-blobs path :layout "check-obj-plain")))))

(check "an index past the end is refused rather than read past the end"
       (complains-about "line 4"
                        (lambda ()
                          (with-scratch (path "v 0.0 0.0 0.0
v 1.0 0.0 0.0
v 0.0 1.0 0.0
f 1 2 9
")
                            (obj:obj-blobs path :layout "check-obj-plain")))))

(check "a layout asking for joints is refused by the name of the field"
       (complains-about "joints"
                        (lambda ()
                          (obj:obj-blobs (fixture) :layout "check-obj-rigged"))))

(check "a layout asking for a field of the wrong width is refused by name"
       (complains-about "pos"
                        (lambda ()
                          (obj:obj-blobs (fixture) :layout "check-obj-narrow"))))

(check "a layout asking for uv against a file with no vt is refused by name"
       (complains-about "uv"
                        (lambda ()
                          (with-scratch (path "v 0.0 0.0 0.0
v 1.0 0.0 0.0
v 0.0 1.0 0.0
vn 0.0 0.0 1.0
f 1//1 2//1 3//1
")
                            (obj:obj-blobs path :layout "check-obj")))))

(check "a layout asking for normals against a file with no vn is refused by name"
       (complains-about "normal"
                        (lambda ()
                          (with-scratch (path "v 0.0 0.0 0.0
v 1.0 0.0 0.0
v 0.0 1.0 0.0
f 1 2 3
")
                            (obj:obj-blobs path :layout "check-obj-flipped")))))

(check "a layout nobody declared is refused"
       (refused (lambda () (obj:obj-blobs (fixture) :layout "check-obj-nonesuch"))))

(check "a word where a number should be is refused rather than skipped"
       (complains-about "line 2"
                        (lambda ()
                          (with-scratch (path "v 0.0 0.0 0.0
v 1.0 nope 0.0
v 0.0 1.0 0.0
f 1 2 3
")
                            (obj:obj-blobs path :layout "check-obj-plain")))))

(check "a v line short of three numbers is refused rather than skipped"
       (complains-about "line 3"
                        (lambda ()
                          (with-scratch (path "v 0.0 0.0 0.0
v 1.0 0.0 0.0
v 0.0 1.0
f 1 2 3
")
                            (obj:obj-blobs path :layout "check-obj-plain")))))

(check "a face of two vertices is refused rather than skipped"
       (complains-about "line 4"
                        (lambda ()
                          (with-scratch (path "v 0.0 0.0 0.0
v 1.0 0.0 0.0
v 0.0 1.0 0.0
f 1 2
")
                            (obj:obj-blobs path :layout "check-obj-plain")))))

(check "a face vertex of four parts is refused rather than skipped"
       (complains-about "line 4"
                        (lambda ()
                          (with-scratch (path "v 0.0 0.0 0.0
v 1.0 0.0 0.0
v 0.0 1.0 0.0
f 1/1/1/1 2 3
")
                            (obj:obj-blobs path :layout "check-obj-plain")))))

(check "a file with no faces at all is refused"
       (complains-about "f line"
                        (lambda ()
                          (with-scratch (path "v 0.0 0.0 0.0
v 1.0 0.0 0.0
v 0.0 1.0 0.0
")
                            (obj:obj-blobs path :layout "check-obj-plain")))))

(check "a file that is not there is refused"
       (refused (lambda ()
                  (obj:obj-blobs (merge-pathnames "test/nonesuch.obj" (root))
                                 :layout "check-obj-plain"))))

(check "materials, groups, smoothing and objects are read past"
       (with-scratch (path "mtllib nowhere.mtl
usemtl none
o thing
g bits
s 1
l 1 2
p 1
vp 0.0 0.0
nonsense whatever
# a comment
v 0.0 0.0 0.0
v 1.0 0.0 0.0
v 0.0 1.0 0.0
f 1 2 3
")
         (= 1 (nth-value 3 (obj:obj-blobs path :layout "check-obj-plain")))))

(check "an exponent and a leading plus are numbers"
       (with-scratch (path "v +1.0e0 -2.5E-1 3.
v 1.0 0.0 0.0
v 0.0 1.0 0.0
f 1 2 3
")
         (equal '(1.0 -0.25 3.0)
                (row-floats (obj:obj-blobs path :layout "check-obj-plain") 0 12))))

(check "a mesh loaded from a file registers and answers its own name"
       (progn
         (geometry:forget "cube")
         (let ((name (obj:obj-mesh (fixture) :layout "check-obj")))
           (and (string= "cube" name)
                (let ((m (geometry:named "cube")))
                  (and m
                       (= +vertices+ (geometry:vertices m))
                       (= +tris+ (geometry:tris m))
                       (equalp (coerce +box+ 'vector) (geometry:bounds m))))))))

(check "a mesh may be given a name of its own"
       (progn
         (geometry:forget "check-obj-named")
         (let ((name (obj:obj-mesh (fixture) :layout "check-obj"
                                             :name "check-obj-named")))
           (and (string= "check-obj-named" name)
                (geometry:named "check-obj-named")))))

(dolist (name '("cube" "check-obj-named"))
  (geometry:forget name))

(dolist (name '("check-obj" "check-obj-flipped" "check-obj-plain"
                "check-obj-rigged" "check-obj-narrow"))
  (layout:forget name))

(format t "~&~d checks, ~d failures~%" *checks* *failures*)
(sb-ext:exit :code (if (plusp *failures*) 1 0))
