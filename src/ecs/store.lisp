(defpackage #:lisp-graphics/ecs/store
  (:use #:cl)
  (:documentation "One component's rows, as a sparse set over typed columns.

A dense array per FIELD, not per component: a component holding a float and a
bit cannot keep both unboxed in one interleaved array, and per-field is the only
layout under which a mixed component stays unboxed throughout.

SPARSE maps an entity to its dense row and DENSE maps back. Membership is two
loads and a compare, add and drop are constant, and the first COUNT entries of
every column are contiguous -- which is what lets a range be split across
workers later.

DROP-ROW moves the last row into the hole, so dense order is the history of
removals and not the order things were made. That is a fact about the world and
iteration order depends on it.")
  (:export #:entity #:store #:make-store #:store-name #:store-fields
           #:store-columns #:store-sparse #:store-dense #:store-count
           #:column #:row #:hasp #:add-row #:drop-row #:grow #:clear
           #:+kinds+ #:kind-type #:kind-zero))
(in-package #:lisp-graphics/ecs/store)

(deftype entity () '(unsigned-byte 32))

(defparameter +kinds+
  '((:f32 single-float 0.0)
    (:f64 double-float 0.0d0)
    (:i32 (signed-byte 32) 0)
    (:u32 (unsigned-byte 32) 0)
    (:bit bit 0)
    (:t t nil))
  "Every field kind, as (keyword element-type zero). A component naming one that
is not here does not compile. Only :T makes the collector trace a column, and a
hundred thousand traced words a cycle is a frame budget.")

(defun kind-type (kind)
  (let ((found (assoc kind +kinds+)))
    (unless found
      (error "~s is not a field kind; it must be one of ~{~a~^ ~}"
             kind (mapcar #'first +kinds+)))
    (second found)))

(defun kind-zero (kind)
  (third (assoc kind +kinds+)))

(defstruct (store (:constructor %store (name fields)))
  (name nil :type symbol)
  (fields #() :type simple-vector)
  (columns #() :type simple-vector)
  (sparse (make-array 0 :element-type '(unsigned-byte 32))
          :type (simple-array (unsigned-byte 32) (*)))
  (dense (make-array 0 :element-type '(unsigned-byte 32))
         :type (simple-array (unsigned-byte 32) (*)))
  (count 0 :type fixnum)
  (cap 0 :type fixnum))

(defmacro column (store index kind)
  "The dense array for one field, typed so the compiler reaches a raw element.

KIND must be a literal keyword: the element type has to be in the code rather
than in a variable, which is why this is a macro."
  `(the (simple-array ,(kind-type kind) (*))
        (svref (store-columns ,store) ,index)))

(defun make-store (name fields)
  "FIELDS is a vector of (field-name . kind)."
  (let ((s (%store name fields)))
    (setf (store-columns s)
          (map 'simple-vector
               (lambda (f) (make-array 0 :element-type (kind-type (cdr f))))
               fields))
    s))

(declaim (inline row hasp))

(defun row (store e)
  "The dense row E occupies in STORE, or -1."
  (declare (type entity e) (optimize (speed 3) (safety 1)))
  (let ((sparse (store-sparse store)))
    (if (>= e (length sparse))
        -1
        (let ((i (aref sparse e)))
          (if (and (< i (store-count store))
                   (= e (aref (store-dense store) i)))
              i
              -1)))))

(defun hasp (store e)
  (not (minusp (row store e))))

(defun %widen (array n kind)
  (let ((out (make-array n :element-type (kind-type kind)
                           :initial-element (kind-zero kind))))
    (replace out array)
    out))

(defun grow (store rows entities)
  "Room for ROWS dense rows and entity ids up to ENTITIES."
  (when (> rows (store-cap store))
    (let ((n (max 16 rows (* 2 (store-cap store)))))
      (setf (store-dense store) (%widen (store-dense store) n :u32)
            (store-columns store)
            (map 'simple-vector
                 (lambda (f column) (%widen column n (cdr f)))
                 (store-fields store) (store-columns store))
            (store-cap store) n)))
  (when (> entities (length (store-sparse store)))
    (setf (store-sparse store)
          (%widen (store-sparse store) (max 64 entities) :u32)))
  store)

(defun add-row (store e)
  "E's row in STORE, making one if it has none."
  (declare (type entity e))
  (let ((have (row store e)))
    (if (minusp have)
        (let ((at (store-count store)))
          (grow store (1+ at) (1+ e))
          (setf (aref (store-dense store) at) e
                (aref (store-sparse store) e) at
                (store-count store) (1+ at))
          (loop :for i :below (length (store-fields store))
                :for kind := (cdr (svref (store-fields store) i))
                :do (setf (aref (svref (store-columns store) i) at)
                          (kind-zero kind)))
          at)
        have)))

(defun drop-row (store e)
  "Take E out, by moving the last row into the hole it leaves."
  (declare (type entity e))
  (let ((at (row store e)))
    (unless (minusp at)
      (let ((last (1- (store-count store))))
        (unless (= at last)
          (let ((moved (aref (store-dense store) last)))
            (setf (aref (store-dense store) at) moved
                  (aref (store-sparse store) moved) at)
            (dotimes (i (length (store-fields store)))
              (setf (aref (svref (store-columns store) i) at)
                    (aref (svref (store-columns store) i) last)))))
        (setf (store-count store) last))
      t)))

(defun clear (store)
  (setf (store-count store) 0))
