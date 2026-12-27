(in-package #:lisp-graphics/studio/shape)

(setf (documentation 'corner-uv 'function) "Six texture coordinates (U V per triangle corner), or NIL if unwrapped coordinates are absent.")

(defun point-addresses (shape points)
  "Normalized positions for selected vertex indices, independent of the mesh's packing order."
  (let ((bounds (bounds shape)))
    (map 'vector (lambda (i)
                   (coerce (loop for v across (aref (shape-points shape) i) for (low high) in bounds
                                 collect (if (< (- high low) 1d-9) .5d0 (/ (- v low) (- high low)))) 'vector))
         points)))

(defun located-points (shape coordinates)
  "Indices of the requested POINT-ADDRESSES. Reject an ambiguous or missing match."
  (let* ((points (used-points (shape-triangles shape))) (positions (point-addresses shape points))
         (known (make-hash-table :test #'equal)))
    (flet ((key (p) (map 'list (lambda (x) (round (* 100000 x))) p)))
      (loop for p across positions for i in points do (push i (gethash (key p) known)))
      (loop for p across coordinates for found = (gethash (key p) known)
            unless (= 1 (length found)) do (return nil)
            collect (first found)))))

(defun retain-row (asset row)
  (let ((result (with-edits asset (append (edits asset) (list row)))))
    (when (member row (lost-edits result)) (error "Selection no longer matches the mesh"))
    result))

(defun move-points (asset coordinates direction amount)
  "Move selected POINT-ADDRESSES by DIRECTION times AMOUNT as a replayable edit."
  (retain-row asset (object "edit" "move" "target" coordinates "direction" direction "amount" amount)))

(defun join-points (asset coordinates)
  "Weld two or more selected vertices at their centroid and remove collapsed triangles."
  (unless (> (length coordinates) 1) (error "Select an edge or loop to join"))
  (retain-row asset (object "edit" "join" "target" coordinates)))

(defun change-uv (asset at dx dy &key (scale 1) (angle 0))
  "Move, rotate by ANGLE degrees and SCALE the UVs of a face at AT, around its UV center."
  (retain-row asset (object "edit" "UV" "at" at "dx" dx "dy" dy "angle" angle "amount" scale)))

(defun paint-surface (asset samples)
  "Keep a stroke on the mesh. Each sample contains three POINT-ADDRESSES and a
vector of three barycentric weights, radius relative to the triangle and RGB."
  (retain-row asset (object "edit" "stroke" "samples" (coerce samples 'vector))))

(defun weld (shape points)
  (let ((first (first points)))
    (setf (aref (shape-points shape) first) (middle shape points)
          (shape-triangles shape)
          (loop for tri in (shape-triangles shape)
                for indices = (mapcar (lambda (i) (if (member i points) first i)) (corners tri))
                when (= 3 (length (remove-duplicates indices))) do (setf (corners tri) indices) and collect tri))))

(defun transform-uv (face row)
  (when (and face (every #'corner-uv face))
    (let* ((angle (* pi (/ (field row "angle") 180))) (scale (field row "amount"))
           (c (* scale (cos angle))) (s (* scale (sin angle)))
           (count (* 3 (length face)))
           (x (/ (loop for tri in face sum (loop for i from 0 below 6 by 2 sum (aref (corner-uv tri) i))) count))
           (y (/ (loop for tri in face sum (loop for i from 1 below 6 by 2 sum (aref (corner-uv tri) i))) count)))
      (unless (plusp scale) (error "UV scale must be positive"))
      (loop for tri in face for uv = (corner-uv tri) do
        (loop for i from 0 below 6 by 2 for dx = (- (aref uv i) x) for dy = (- (aref uv (1+ i)) y)
              do (setf (aref uv i) (+ x (field row "dx") (* c dx) (- (* s dy)))
                       (aref uv (1+ i)) (+ y (field row "dy") (* s dx) (* c dy)))))
      t)))

(defun restore-stroke (shape samples)
  (let ((matched nil))
    (loop for sample across samples for points = (located-points shape (aref sample 0))
          for tri = (and points (find-if (lambda (tri) (subsetp points (corners tri))) (shape-triangles shape)))
          for ink = (aref sample 1)
          do (unless (and tri (= 3 (length points))) (return-from restore-stroke nil))
             (push (cons tri (concatenate 'vector (mapcar (lambda (i) (aref ink (position i points))) (corners tri))
                                          (subseq ink 3))) matched))
    (loop for (tri . ink) in (nreverse matched) do (push ink (marks tri))) t))

(defmethod replay-surface ((shape shape) row)
  (let* ((action (field row "edit")) (target (field row "target")) (points (and target (located-points shape target))))
    (cond ((equal action "UV") (transform-uv (face-at shape (field row "at")) row))
          ((equal action "stroke") (restore-stroke shape (field row "samples")))
          ((equal action "join") (when points (weld shape points) t))
          ((equal action "move") (when points (shift shape points (math:v3scale (field row "direction") (field row "amount"))) t))
          (t (error "Unknown surface edit ~S" action)))))

(define-edit hard ("Hard edge") (shape face amount colour)
  (let ((hard (not (every #'sharp face))))
    (dolist (tri face) (setf (sharp tri) hard))))

(define-edit bridge ("Bridge" :whole t) (shape face amount colour)
  (let ((loops (boundary-loops shape)))
    (unless (and (= (length loops) 2) (= (length (first loops)) (length (second loops))))
      (error "Bridge needs two open loops with the same vertex count"))
    (let* ((a (first loops)) (b (reverse (second loops))) (points (shape-points shape))
           (best (first (sort (loop for i below (length b) collect (append (nthcdr i b) (subseq b 0 i)))
                              #'< :key (lambda (ring)
                                         (loop for i in a for j in ring
                                               sum (math:v3len (math:v3- (aref points i) (aref points j)))))))))
      (when (loop for i in a for j in best
                  always (some (lambda (tri) (and (member i (corners tri)) (member j (corners tri)))) (shape-triangles shape)))
        (error "These loops are already connected"))
      (loop for (x y) on (append a (list (first a))) for (z w) on (append best (list (first best)))
            while y do (push (triangle x y w "") (shape-triangles shape)) (push (triangle x w z "") (shape-triangles shape))))))

(defun flat-faces (shape)
  (let ((left (shape-triangles shape)))
    (if (> (length left) 512) (mapcar #'list left)
        (loop while left for face = (face-of shape (first left))
              do (setf left (remove-if (lambda (triangle) (member triangle face)) left))
              collect face))))

(define-edit unwrap ("Unwrap" :whole t) (shape face amount colour)
  (let* ((faces (flat-faces shape)) (columns (ceiling (sqrt (length faces)))) (rows (ceiling (length faces) columns)))
    (loop for plane in faces for i from 0
          for n = (map 'list #'abs (normal-of shape (first plane)))
          for axes = (remove (position (reduce #'max n) n) '(0 1 2))
          for points = (mapcar (lambda (j) (aref (shape-points shape) j)) (used-points plane))
          for extents = (loop for k in axes collect (list (loop for p in points minimize (aref p k))
                                                            (loop for p in points maximize (aref p k))))
          for span = (max 1d-8 (loop for (low high) in extents maximize (- high low)))
          do (loop for tri in plane do
               (setf (corner-uv tri)
                     (coerce (loop for p in (corner-points shape tri)
                                   append (loop for k in axes for (low high) in extents
                                                for u in (list (mod i columns) (floor i columns)) for total in (list columns rows)
                                                collect (/ (+ u .5d0 (* .88d0 (/ (- (aref p k) (/ (+ low high) 2)) span))) total)))
                             'vector))))))


(defun edge-loop (shape edge)
  "Follow EDGE through opposite edges on adjacent quads. Stop at poles and open
boundaries. The result is the unique vertex indices along the entire strip."
  (let ((seen (make-hash-table :test 'equal)) (around (make-hash-table :test 'equal))
        (open (list edge)) (out nil))
    (flet ((key (e) (sort (copy-list e) #'<)))
      (loop for face in (flat-faces shape) for edges = (face-outline shape face)
            when (= (length edges) 4)
              do (loop for side in edges
                       for opposite = (find-if (lambda (pair) (not (intersection pair side))) edges)
                       when opposite do (push opposite (gethash (key side) around))))
      (loop while open for pair = (key (pop open))
            unless (gethash pair seen)
              do (setf (gethash pair seen) t)
                 (dolist (index pair) (pushnew index out))
                 (dolist (next (gethash pair around)) (push next open))))
    (nreverse out)))

(defun match-points (before after addresses)
  (when addresses
    (let ((old (located-points before addresses)))
      (when old
        (let ((new (loop for i in old for p = (aref (shape-points before) i)
                         collect (position-if (lambda (q) (< (math:v3len (math:v3- p q)) 1d-6))
                                              (shape-points after)))))
          (when (every #'identity new) (point-addresses after new)))))))


(defun reduced-mesh (asset resolution)
  "Derive a lower-detail asset without changing the editable source or its colliders.
Cluster vertices on a RESOLUTION-cell grid and discard collapsed faces."
  (check-type resolution (integer 1 100))
  (let* ((original (field asset "artifact")) (shape (shape-of original)) (bounds (bounds shape))
         (clusters (make-hash-table :test 'equal)) (by-index (make-hash-table))
         (span (max 1d-8 (loop for (low high) in bounds maximize (- high low)))))
    (loop for p across (shape-points shape) for i from 0
          for key = (loop for x across p for (low high) in bounds collect (round (* resolution (/ (- x low) span))))
          do (push i (gethash key clusters)))
    (loop for ids being the hash-values of clusters
          do (setf (aref (shape-points shape) (first ids)) (middle shape ids))
             (loop for i in ids do (setf (gethash i by-index) (first ids))))
    (setf (shape-triangles shape)
          (loop for tri in (shape-triangles shape)
                for vertices = (mapcar (lambda (i) (gethash i by-index)) (corners tri))
                when (= 3 (length (remove-duplicates vertices)))
                  do (setf (corners tri) vertices) and collect tri))
    (let* ((mesh (artifact-of shape original)) (copy (alexandria:copy-hash-table asset)))
      (when (field original "colliders") (setf (gethash "colliders" mesh) (field original "colliders")))
      (setf (gethash "artifact" copy) mesh (gethash "artifactHash" copy) (content-id mesh)
            (gethash "sourceModel" copy) asset)
      (remhash "base" copy) (remhash "edits" copy)
      copy)))
