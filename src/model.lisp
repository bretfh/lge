(defpackage #:lisp-graphics/model
  (:use #:cl)
  (:local-nicknames (#:resource #:lisp-graphics/resource))
  (:documentation "Read jointed triangle models with per-corner color and surface.
Register resources with :kind :jointed-model. No extension is claimed.")
  (:export #:read-model #:decode #:part #:name #:pivot #:points #:faces
           #:invalid-model #:problem-part #:problem-face))
(in-package #:lisp-graphics/model)

(defclass part ()
  ((name :initarg :name :reader name)
   (pivot :initarg :pivot :reader pivot)
   (points :initarg :points :reader points)
   (faces :initarg :faces :reader faces))
  (:documentation "One joint and its local triangles in the source document's drawing order."))

(setf (documentation 'name 'function) "The joint's case-sensitive string identifier."
      (documentation 'pivot 'function) "Read-only vector of X, Y, Z and X rotation in radians."
      (documentation 'points 'function) "Read-only list of (X Y Z RGB SURFACE) corners. Local XYZ are single floats. RGB is a 24-bit integer and SURFACE a project-defined byte."
      (documentation 'faces 'function) "Read-only vector mapping each local triangle to its zero-based document face.")

(define-condition invalid-model (error)
  ((part :initarg :part :reader problem-part)
   (face :initarg :face :reader problem-face)
   (reason :initarg :reason :reader reason))
  (:documentation "A jointed model with invalid data or ambiguous corner provenance.")
  (:report (lambda (condition stream)
             (format stream "Invalid model~@[ part ~S~]~@[ face ~D~]. ~A"
                     (problem-part condition) (problem-face condition) (reason condition)))))

(setf (documentation 'problem-part 'function) "Name of the affected part, or NIL for a document error."
      (documentation 'problem-face 'function) "Zero-based affected triangle number, or NIL for a wider error.")

(defun reject (part face format &rest args)
  (error 'invalid-model :part part :face face :reason (apply #'format nil format args)))

(defun array-of (table key &optional count)
  (let ((data (gethash key table)))
    (unless (and (vectorp data) (not (stringp data)) (or (null count) (= count (length data))))
      (reject nil nil "Expected an array~@[ of length ~D~] for ~A" count key))
    data))

(defun validate (mesh)
  (unless (hash-table-p mesh) (reject nil nil "Missing mesh"))
  (let* ((xyz (array-of mesh "positions")) (parts (array-of mesh "parts"))
         (indices (array-of mesh "indices" (* 3 (length parts)))))
    (unless (and (plusp (length parts)) (zerop (mod (length xyz) 3)) (every #'realp xyz))
      (reject nil nil "Expected triangles with XYZ positions"))
    (dolist (key '("colours" "sourceCorners"))
      (when (gethash key mesh) (array-of mesh key (length parts))))
    (loop for part across parts for face from 0 do
      (unless (and (stringp part) (plusp (length part))) (reject part face "Missing part name"))
      (dotimes (k 3)
        (let ((index (aref indices (+ (* 3 face) k))))
          (unless (and (integerp index) (<= 0 index) (< (* 3 index) (length xyz)))
            (reject part face "Bad vertex index ~S" index)))))))

(defun position-key (mesh index)
  (let ((xyz (gethash "positions" mesh)) (offset (* 3 index)))
    (loop for i from offset below (+ offset 3) collect (aref xyz i))))

(defun face-key (mesh face indexed)
  (let ((indices (gethash "indices" mesh)))
    (loop for j below 3 for index = (aref indices (+ (* 3 face) j))
          collect (if indexed index (position-key mesh index)))))

(defun correspondence (base artifact)
  (let ((indexed (equalp (gethash "positions" base) (gethash "positions" artifact)))
        (matches (make-hash-table :test 'equal)))
    (loop for part across (gethash "parts" base) for face from 0
          for row = (face-key base face indexed)
          do (loop for perm in '((0 1 2) (1 2 0) (2 0 1))
                   for key = (cons part (mapcar (lambda (i) (nth i row)) perm))
                   do (push (map 'vector (lambda (i) (+ (* 3 face) i)) perm) (gethash key matches))))
    (lambda (part face)
      (let* ((row (face-key artifact face indexed))
             (forward (gethash (cons part row) matches))
             (found (or forward (gethash (cons part (reverse row)) matches))))
        (when (cdr found) (reject part face "Ambiguous face. Supply sourceCorners."))
        (if forward (first found) (reverse (first found)))))))

(defun sources (base artifact)
  (let* ((explicit (gethash "sourceCorners" artifact))
         (parts (gethash "parts" base))
         (match (unless (or explicit (eq base artifact)) (correspondence base artifact))))
    (lambda (part face)
      (let* ((offset (* 3 face))
             (source (cond ((eq base artifact) (vector offset (1+ offset) (+ offset 2)))
                           (explicit (aref explicit face))
                           (t (funcall match part face)))))
        (unless (or (and (not explicit) (null source))
                    (and (vectorp source) (not (stringp source))
                         (or (zerop (length source))
                             (and (= 3 (length source) (length (remove-duplicates source)))
                                  (every (lambda (i) (and (integerp i) (<= 0 i) (< i (* 3 (length parts))))) source)
                                  (let ((f (floor (aref source 0) 3)))
                                    (and (equal part (aref parts f))
                                         (every (lambda (i) (= f (floor i 3))) source)))))))
          (reject part face "Bad sourceCorners"))
        (when (plusp (length source)) source)))))

(defun local-point (xyz index pivot tint surface part face)
  (unless (and (typep tint '(unsigned-byte 24)) (typep surface '(unsigned-byte 8)))
    (reject part face "Expected RGB and a surface byte, got ~S and ~S" tint surface))
  (let* ((j (* index 3)) (x (- (aref xyz j) (aref pivot 0)))
         (y (- (aref xyz (1+ j)) (aref pivot 1))) (z (- (aref xyz (+ j 2)) (aref pivot 2)))
         (c (cos (aref pivot 3))) (s (sin (aref pivot 3))))
    (flet ((component (value)
             (unless (<= most-negative-single-float value most-positive-single-float)
               (reject part face "Local coordinates must fit a finite single float"))
             (float value 1.0)))
      (list (component x) (component (+ (* y c) (* z s))) (component (- (* z c) (* y s))) tint surface))))

(defun painted (paint initial part face)
  (when (and paint (not (equal paint "")))
    (unless (and (stringp paint) (= 7 (length paint)) (char= #\# (char paint 0))
                 (loop for i from 1 to 6 always (digit-char-p (char paint i) 16)))
      (reject part face "Expected #RRGGBB, got ~S" paint))
    (unless (equal paint initial) (parse-integer paint :start 1 :radix 16))))

(defun decode (document &key material)
  "Return a fresh list of parts from a parsed jointed model DOCUMENT.
Studio edits can store sourceCorners as three original corner offsets per
face. Without them match unchanged triangles by part and indices or XYZ.
For a new face supply MATERIAL, called with part name, face and corner
(all indices zero-based) to return RGB and surface as two values. Ambiguous
matches signal INVALID-MODEL. Never mutate the document or publish a mesh."
  (let* ((asset (and (hash-table-p document) (gethash "asset" document)))
         (art (and (hash-table-p asset) (gethash "artifact" asset))))
    (validate art)
    (let* ((base (gethash "base" asset art)) (joints (gethash "joints" asset))
           (indices (gethash "indices" art)) (xyz (gethash "positions" art))
           (paint (gethash "colours" art)) (rows (make-hash-table :test 'equal))
           (numbers (make-hash-table :test 'equal)))
      (when (and (eq base art) (gethash "sourceCorners" art))
        (reject nil nil "sourceCorners requires an original base mesh"))
      (unless (hash-table-p joints) (reject nil nil "Missing joints"))
      (unless (eq base art) (validate base))
      (let* ((n (/ (length (gethash "positions" base)) 3))
             (tints (array-of base "tints" n)) (surfaces (array-of base "surfaces" n))
             (original (gethash "indices" base)) (initial (gethash "colours" base))
             (resolve (sources base art)))
        (loop for part across (gethash "parts" art) for face from 0
              for pivot = (gethash part joints)
              for source = (funcall resolve part face)
              for color = (painted (and paint (aref paint face))
                                   (and source initial (aref initial (floor (aref source 0) 3))) part face)
              do (unless (and (vectorp pivot) (= (length pivot) 4) (every #'realp pivot))
                   (reject part face "Expected a joint with XYZ and an angle"))
                 (unless (or source material) (reject part face "No source triangle. Supply an explicit material."))
                 (push face (gethash part numbers))
                 (dotimes (k 3)
                   (multiple-value-bind (tint surface)
                       (if source
                           (let ((i (aref original (aref source k)))) (values (aref tints i) (aref surfaces i)))
                           (funcall material part face k))
                     (push (local-point xyz (aref indices (+ (* 3 face) k)) pivot (or color tint) surface part face)
                           (gethash part rows))))))
      (loop for name being the hash-keys of joints
            for vertices = (gethash name rows)
            unless vertices do (reject name nil "No triangles for joint")
            collect (make-instance 'part :name (copy-seq name) :pivot (copy-seq (gethash name joints))
                                   :points (nreverse vertices) :faces (coerce (nreverse (gethash name numbers)) 'vector))))))

(defun read-model (file &key material)
  "Read a jointed triangle model FILE into named parts. See DECODE for MATERIAL.
Register a file as :kind :jointed-model to use the default strict reader."
  (decode (com.inuoe.jzon:parse (pathname file)) :material material))

(resource:register-kind :jointed-model :read 'read-model)
