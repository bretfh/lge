(in-package #:lisp-graphics/scene/rig)


(defun named-array (names)
  (unless (and (vectorp names) (plusp (length names))
               (every (lambda (s) (and (stringp s) (plusp (length (string-trim " " s))))) names)
               (= (length names) (length (remove-duplicates names :test #'equal))))
    (error "Give every joint and part a different name"))
  names)

(defun fitted-chain (artifact)
  "Return editable name, parent and XYZ rows along the longest axis of a baked mesh."
  (let* ((points (field artifact "positions"))
         (low (loop for a below 3 collect (loop for j from a below (length points) by 3 minimize (aref points j))))
         (high (loop for a below 3 collect (loop for j from a below (length points) by 3 maximize (aref points j))))
         (sizes (mapcar #'- high low))
         (axis (if (= (second sizes) (reduce #'max sizes)) 1 (position (reduce #'max sizes) sizes))))
    (coerce (loop for name in '("Root" "Middle" "Tip") for i from 0
                  for center = (map 'vector (lambda (x y) (/ (+ x y) 2d0)) low high)
                  do (setf (aref center axis) (+ (nth axis low) (* .5d0 i (nth axis sizes))))
                  collect (concatenate 'vector (vector name (1- i)) center)) 'vector)))

(defun influence (part vertex joint)
  "Return JOINT's total weight at VERTEX of a named source PART."
  (loop for i from (* 4 vertex) repeat 4
        when (= joint (aref (field part "joints") i)) sum (aref (field part "weights") i)))

(defun put-influences (part vertex slots)
  (loop for i from (* 4 vertex) repeat 4 for slot = (pop slots)
        do (setf (aref (field part "joints") i) (if slot (car slot) 0)
                 (aref (field part "weights") i) (if slot (cdr slot) 0))))

(defun paint-weight (source part vertex joint weight)
  "Set one influence in a detached SOURCE. Redistribute the remainder proportionally
among the three strongest other joints, using the parent for an otherwise rigid vertex."
  (let* ((p (aref (field source "parts") part)) (parents (field (field source "model") "parents"))
         (parent (aref parents joint))
         (others (loop for i from (* 4 vertex) repeat 4
                       for j = (aref (field p "joints") i) for w = (aref (field p "weights") i)
                       when (and (/= j joint) (plusp w)) collect (cons j w))))
    (unless (<= 0 weight 1) (error "Weight must be between zero and one"))
    (when (and (< weight 1) (null others))
      (unless (> (length parents) 1) (error "A single joint needs full weight"))
      (setf others (list (cons (cond ((>= parent 0) parent) ((zerop joint) 1) (t 0)) 1))))
    (when (and (plusp weight) (= 4 (length others)))
      (setf others (subseq (sort others #'> :key #'cdr) 0 3)))
    (let ((sum (reduce #'+ others :key #'cdr)))
      (dolist (pair others) (setf (cdr pair) (* (- 1d0 weight) (/ (cdr pair) sum)))))
    (when (plusp weight) (push (cons joint weight) others))
    (put-influences p vertex others)
    source))

(defun bind-rig (name artifact &optional (rows (fitted-chain artifact)))
  "Bind a baked mesh to editable NAME, parent index and XYZ rows in bind space.
Return an independent .rig source with a rest clip and four nearest-joint influences."
  (let* ((joints (named-array (map 'vector (lambda (row) (aref row 0)) rows)))
         (parents (map 'vector (lambda (row) (aref row 1)) rows))
         (n (length rows)) (rests (make-array n)) (inverses (make-array n))
         (points (copy-seq (field artifact "positions"))) (count (/ (length points) 3))
         (part (object "name" name "positions" points "indices" (copy-seq (field artifact "indices"))
                       "joints" (make-array (* 4 count)) "weights" (make-array (* 4 count)))))
    (unless (<= 1 n 256) (error "Fit between 1 and 256 joints"))
    (loop for j below n for parent across parents for row across rows
          do (unless (and (integerp parent) (<= -1 parent (1- j))) (error "Parent must precede its child"))
             (let* ((xyz (subseq row 2)) (offset (if (= -1 parent) xyz (map 'vector #'- xyz (subseq (aref rows parent) 2)))))
               (setf (aref rests j) (vector offset #(0 0 0 1) #(1 1 1))
                     (aref inverses j) (concatenate 'vector #(1 0 0 0 0 1 0 0 0 0 1 0) (map 'vector #'- xyz) #(1)))))
    (loop for v below count for start from 0 by 3
          for slots = (loop for row across rows for j from 0
                            for d = (loop for k below 3 sum (expt (- (aref points (+ start k)) (aref row (+ 2 k))) 2))
                            collect (cons j (/ 1d0 (max 1d-12 d))))
          for kept = (subseq (sort slots #'> :key #'cdr) 0 (min n 4))
          for total = (reduce #'+ kept :key #'cdr)
          do (dolist (pair kept) (setf (cdr pair) (/ (cdr pair) total)))
             (put-influences part v kept))
    (object "format" "lge/rig/1" "model" (object "name" name "joints" joints "parents" parents
                                                "clips" #("Rest") "durations" #(1) "parts" (vector name))
            "rests" rests "inverses" inverses "parts" (vector part))))

(defun source-tracks (rig)
  (flet ((keys (channel)
           (if channel (map 'vector (lambda (key) (coerce key 'vector)) (channel-keys channel)) #())))
    (map 'vector (lambda (clip)
                   (map 'vector (lambda (track)
                                  (vector (keys (and track (skin::track-translate track)))
                                          (keys (and track (skin::track-rotate track)))
                                          (keys (and track (skin::track-scale track)))))
                        (skin:tracks clip)))
         (rig-clips rig))))

(defun source-clip (kind i duration rests tracks)
  (let ((id (format nil "~A/~D" kind i)))
    (when (and tracks (/= (length tracks) (length rests))) (error "Expected one track per joint"))
    (skin:clip id :skeleton kind :duration duration
               :joints (loop for rest across rests for j from 0
                             collect (flet ((channel (k)
                                              (if tracks (map 'list (lambda (v) (coerce v 'list)) (aref (aref tracks j) k))
                                                  (list (cons 0 (coerce (aref rest k) 'list))))))
                                       (list j :translate (channel 0) :rotate (channel 1) :scale (channel 2)))))
    (skin:clip-named id)))

(defun source-part (part i n)
  (let* ((name (field part "name")) (points (field part "positions")) (indices (field part "indices"))
         (joints (field part "joints")) (weights (field part "weights")) (count (/ (length points) 3)))
    (unless (and (integerp count) (plusp count) (every #'realp points)
                 (plusp (length indices)) (zerop (mod (length indices) 3))
                 (every (lambda (v) (and (integerp v) (<= 0 v (1- count)))) indices)
                 (= (length joints) (length weights) (* count 4))
                 (every (lambda (j) (and (integerp j) (<= 0 j (1- n)))) joints)
                 (every (lambda (w) (and (realp w) (<= 0 w 1))) weights)
                 (loop for k from 0 below (length weights) by 4
                       always (< (abs (- 1 (reduce #'+ weights :start k :end (+ k 4)))) 1d-4)))
      (error "Invalid geometry or weights for ~A" name))
    (flet ((singles (v) (map '(simple-array single-float (*)) (lambda (x) (float x 1f0)) v)))
      (make-instance 'part :index i :name name :mesh name :material nil
                     :prim (glb::make-prim :positions (singles points) :indices indices :count count
                                           :weights (singles weights) :joints joints)))))

(defun source-id (source)
  (let* ((info (field source "model"))
         (data (vector (field info "name") (field info "joints") (field info "parents") (field info "clips")
                       (field info "durations") (field source "rests") (field source "inverses") (field source "tracks")
                       (map 'vector (lambda (p) (vector (field p "name") (field p "positions") (field p "indices")
                                                        (field p "joints") (field p "weights"))) (field source "parts")))))
    (lisp-graphics/serve/digest:hash-of (lisp-graphics/files:octets (com.inuoe.jzon:stringify data)))))

(defun register-source (source)
  "Validate and register an independent .rig revision. Return its stable scene kind."
  (unless (equal (field source "format") "lge/rig/1") (error "Expected an LGE rig"))
  (let* ((data (com.inuoe.jzon:parse (com.inuoe.jzon:stringify source)))
         (revision (source-id data)) (kind (concatenate 'string "Bound-" revision)))
    (unless (find-rig kind)
      (let* ((info (field data "model")) (name (field info "name"))
             (joints (named-array (field info "joints"))) (n (length joints))
             (parents (field info "parents")) (inverse (field data "inverses")) (rests (field data "rests"))
             (names (named-array (field info "clips"))) (durations (field info "durations")) (tracks (field data "tracks"))
             (parts (coerce (loop for part across (field data "parts") for i from 0 collect (source-part part i n)) 'vector)))
        (named-array (map 'vector #'part-name parts))
        (unless (and (stringp name) (<= 1 n 16384) (= n (length rests) (length inverse) (length parents))
                     (= (length names) (length durations)) (every #'plusp durations)
                     (or (and tracks (= (length tracks) (length names))) (= 1 (length names)))
                     (loop for rest across rests always (and (= (length rest) 3)
                                (loop for row across rest for width in '(3 4 3) always (and (= (length row) width) (every #'realp row))))))
          (error "Invalid skeleton or animation"))
        (skin:skeleton kind :joints joints :parents parents :inverses inverse)
        (let* ((model (glb::make-model :joints joints :parents parents :inverses inverse
                                       :rests (map 'vector (lambda (row) (map 'list (lambda (v) (coerce v 'list)) row)) rests)
                                       :prims (map 'list #'part-prim parts)
                                       :anims (loop for label across names for d across durations collect (glb::make-anim :name label :duration d))))
               (clips (coerce (loop for d across durations for i from 0 collect (source-clip kind i d rests (and tracks (aref tracks i)))) 'vector))
               (rig (make-instance 'rig :kind kind :name name :revision revision :model model :parts parts
                                        :skeleton (skin:skeleton-named kind) :clips clips)))
          (register-figure kind (length clips) n)
          (setf *rigs* (append *rigs* (list rig))))))
    kind))

(defun load-embedded (type source)
  (unless (equal type (register-source source)) (error "Figure data does not match ~A" type)))
(setf lisp-graphics/scene/document::*load-figure* #'load-embedded)


(defun transfer-binding (source artifact)
  "Transfer a single .rig part onto repacked geometry. Require the same oriented
triangles and a unique influence set at each position. Reject changed geometry."
  (unless (= 1 (length (field source "parts"))) (error "Choose a single-part rig"))
  (let* ((result (com.inuoe.jzon:parse (com.inuoe.jzon:stringify source)))
         (part (aref (field result "parts") 0)) (name (field part "name"))
         (before (field part "positions")) (after (field artifact "positions"))
         (indices (field artifact "indices")) (old (make-hash-table :test 'equal))
         (faces (make-hash-table :test 'equal))
         (joints (make-array (* 4 (/ (length after) 3)))) (weights (make-array (length joints))))
    (when (and (field artifact "parts")
               (not (every (lambda (key) (equal key name)) (field artifact "parts"))))
      (error "Part name does not match ~A" name))
    (labels ((point (points i)
               (loop for j from (* 3 i) repeat 3 collect (round (* 100000d0 (aref points j)))))
             (face (p ids i)
               (let ((corners (loop for j from i repeat 3 collect (point p (aref ids j)))))
                 (first (sort (loop repeat 3 collect corners do (setf corners (append (rest corners) (list (first corners)))))
                              #'string< :key #'prin1-to-string)))))
      (loop for i below (/ (length before) 3) for key = (point before i)
            for row = (loop for j from (* i 4) repeat 4 collect (list (aref (field part "joints") j) (aref (field part "weights") j)))
            do (when (and (gethash key old) (not (equalp (gethash key old) row))) (error "Ambiguous vertex weights"))
               (setf (gethash key old) row))
      (loop with ids = (field part "indices") for i below (length ids) by 3 do (incf (gethash (face before ids i) faces 0)))
      (loop for i below (length indices) by 3 do (decf (gethash (face after indices i) faces 0)))
      (unless (loop for n being the hash-values of faces always (zerop n)) (error "Different triangles in ~A" name))
      (loop for i below (/ (length after) 3) for key = (point after i)
            for row = (or (gethash key old) (error "Missing vertex in ~A" name))
            do (loop for (j w) in row for k from (* i 4) do (setf (aref joints k) j (aref weights k) w))))
    (setf (gethash "positions" part) (copy-seq after) (gethash "indices" part) (copy-seq indices)
          (gethash "joints" part) joints (gethash "weights" part) weights)
    result))
