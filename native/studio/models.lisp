(in-package #:lisp-graphics/studio/native)

(defun open-model-editor (scene path)
  (let* ((panel (scene-mesh scene)) (current (model-work panel)) (file (namestring path)))
    (cond ((and current (not (equal (model-session-saved current) (model-text current))))
           (unless (and (equal file (model-session-path current)) (equal file (car (model-session-stamp current))))
             (error "Save the changes to ~A in Models first." (model-session-path current))))
          (t (let ((model (make-model-session :path file)))
               (model-file model nil)
               (setf (model-work panel) model))))
    (act scene :models nil)))

(defun model-uv-layout (shape width height)
  (let* ((size (max 1 (- (min width height) 32))) (left (/ (- width size) 2)) (bottom (/ (+ height size) 2)))
    (loop for tri in (shape:shape-triangles shape) for uv = (shape:corner-uv tri)
          when uv collect (list tri (loop for i from 0 below 6 by 2
                                         collect (list (+ left (* size (aref uv i))) (- bottom (* size (aref uv (1+ i))))))))))

(defun model-tools (model)
  (apply #'db-row
         (loop for mode in (if (model-session-flat model) '(:face :brush) '(:vertex :edge :face :loop :ring :part :brush))
               collect (ui:button (string-capitalize mode) :id (title "pick-~(~A~)" mode) :on-activate :pick-mode :value mode
                                  :style (if (eq mode (model-session-mode model)) :selected :button) :width :grow))))

(defun connected-model-points (shape face)
  (let ((known (make-hash-table)) (open (shape::used-points face)) (got nil))
    (loop for tri in (shape:shape-triangles shape) do
      (loop for i in (shape::corners tri) do (push tri (gethash i known))))
    (loop while open for point = (pop open)
          unless (member point got)
            do (push point got)
               (loop for tri in (gethash point known) do (setf open (append (shape::corners tri) open))))
    got))

(defun closest-edge (face triangles x y)
  (let ((screen (make-hash-table)) (edge nil) (best nil))
    (loop for (tri points) in triangles do
      (loop for i in (shape::corners tri) for point in points do (setf (gethash i screen) point)))
    (loop for pair in (shape:face-outline nil face)
          for (u v) = (gethash (first pair) screen) for (a b) = (gethash (second pair) screen)
          for dx = (- a u) for dy = (- b v)
          for ratio = (min 1 (max 0 (/ (+ (* dx (- x u)) (* dy (- y v))) (max 1d-8 (+ (* dx dx) (* dy dy))))))
          for distance = (abs (complex (- x u (* ratio dx)) (- y v (* ratio dy))))
          when (or (not best) (< distance best)) do (setf edge pair best distance))
    edge))

(defun selected-vertices (mode shape triangles hit x y)
  (let ((face (shape:face-of shape (first hit))))
    (case mode
      (:vertex (let* ((points (second hit)) (distances (loop for (a b) in points collect (abs (complex (- x a) (- y b))))))
                 (list (nth (position (reduce #'min distances) distances) (shape::corners (first hit))))))
      (:edge (closest-edge face triangles x y))
      (:ring (shape:edge-loop shape (closest-edge face triangles x y)))
      (:loop (remove-duplicates (apply #'append (shape:face-outline shape face))))
      (:part (connected-model-points shape face)))))

(defun model-marks (tri points)
  (loop for mark in (reverse (shape::marks tri))
        for x = (loop for weight across mark for p in points sum (* weight (first p)))
        for y = (loop for weight across mark for p in points sum (* weight (second p)))
        for r = (* (aref mark 3) (projected-span points))
        for hard = (if (= (length mark) 8) (/ (aref mark 5) 100) 1)
        for flow = (if (= (length mark) 8) (/ (aref mark 6) 100) 1)
        for grain = (if (= (length mark) 8) (/ (aref mark 7) 100) 0)
        for layers = (if (= hard 1) 1 6)
        for fraction = (- 1 (* grain (mod (* (aref mark 0) 2417) 1)))
        do (loop for j from layers downto 1
                 for size = (* r fraction (+ hard (* (- 1 hard) (/ j layers))))
                 do (p:rect p:*surface* (- x size) (- y size) (* 2 size) (* 2 size)
                            (aref mark 4) size nil (/ flow layers)))))

(defun projected-span (points)
  (loop for ((x y) (a b)) on (append points (list (first points))) while a
        maximize (abs (complex (- a x) (- b y)))))

(defun paint-sample (shape hit x y radius rgb tip)
  (destructuring-bind ((a b &rest z1) (c d &rest z2) (u v &rest z3)) (second hit)
    (declare (ignore z1 z2 z3))
    (let* ((det (+ (* (- d v) (- a u)) (* (- u c) (- b v))))
           (l1 (/ (+ (* (- d v) (- x u)) (* (- u c) (- y v))) det))
           (l2 (/ (+ (* (- v b) (- x u)) (* (- a u) (- y v))) det)))
      (vector (shape:point-addresses shape (shape::corners (first hit)))
              (vector l1 l2 (- 1 l1 l2) (/ radius (max 1 (projected-span (second hit)))) rgb
                      (second tip) (third tip) (fifth tip))))))

(defun model-handles (model shape triangles)
  (let ((ids (when (model-session-vertices model)
               (shape:located-points shape (model-session-vertices model))))
        (radius (model-session-brush-size model)))
    (loop for (tri points) in triangles do
      (loop for i in (shape::corners tri) for (x y) in points
            when (member i ids) do (p:circle p:*surface* x y 6 (ui:ink :accent))))
    (loop for (x y) in (model-session-stroke model)
          do (p:circle p:*surface* x y radius (parse-color (model-session-paint model))))))

(defun model-selection-tools (model)
  (cond ((model-session-flat model)
         (let ((off (not (model-session-selection model))))
           (list (studio-section "UV face")
                 (db-row (model-button "spin" "Turn 90" :spin off) (model-button "smaller" "Smaller" :shrink off)
                         (model-button "larger" "Larger" :grow off)))))
        ((model-session-vertices model)
         (list (studio-section "Move" (title "~D points" (length (model-session-vertices model))))
               (db-row (model-button "dx" "X" :across) (model-button "dy" "Y" :up) (model-button "dz" "Z" :depth)
                       (model-button "join" "Join" :join (< (length (model-session-vertices model)) 2)))))))

(defun toggle-model-uv (model)
  (unless (or (model-session-flat model) (some #'shape:corner-uv (shape:shape-triangles (model-view-shape model))))
    (model-operation model "unwrap"))
  (setf (model-session-flat model) (not (model-session-flat model))
        (model-session-mode model) :face (model-session-vertices model) nil
        (model-session-status model)
        (cond ((not (model-session-flat model)) "Select vertices, edges, faces or a connected part.")
              ((not (every #'shape:corner-uv (shape:shape-triangles (model-view-shape model))))
               "Some triangles have no UVs. Unwrap replaces the current layout and includes every face.")
              (t "Drag a face to move it in UV space, or paint with Brush."))))

(defun change-selection (model action &optional (amount (model-session-amount model)))
  (with-slots (asset vertices selection) model
    (case action
      (:join (replace-model model (shape:join-points asset vertices)) (setf selection nil))
      ((:spin :shrink :grow)
       (replace-model model (shape:change-uv asset selection 0 0 :angle (if (eq action :spin) 90 0)
                                             :scale (case action (:shrink .8d0) (:grow 1.25d0) (t 1)))))
      (t (let* ((axis (ecase action (:up #(0 1 0)) (:across #(1 0 0)) (:depth #(0 0 1))))
                (before (model-view-shape model)) (ids (shape:located-points before vertices))
                (goals (loop for i in ids collect (math:v3+ (aref (shape:shape-points before) i) (math:v3scale axis amount)))))
           (replace-model model (shape:move-points asset vertices axis amount))
           (let* ((after (model-view-shape model))
                  (new (loop for p in goals collect (position p (shape:shape-points after) :test #'equalp))))
             (setf selection nil vertices (when (every #'identity new) (shape:point-addresses after new)))))))))

(defmethod ui:handle-action ((panel mesh-panel) (verb (eql :pick-mode)) event)
  (with-slots (mode vertices selection stroke gesture status) (model-work panel)
    (setf mode (ui:event-value event) vertices nil selection nil stroke nil gesture nil
          status (case mode
                   (:brush "Paint on the model or UV view. One stroke makes one edit.")
                   (:face "Select a face. Drag vertically to pull it.")
                   (t "Pick on the mesh, then drag vertically or move by Amount on X, Y or Z.")))))

(defun model-pointer (panel model pointer)
  (destructuring-bind (kind x y &rest rest) pointer
    (declare (ignore rest))
    (destructuring-bind (left top width height) (ui:bounds panel "model-canvas")
      (declare (ignore left top))
      (with-slots (selection vertices gesture stroke mode aligned angle tilt flat asset brush-size paint tip) model
        (when (eq kind :down)
          (setf gesture (list x y angle tilt) selection nil vertices nil stroke nil))
        (when gesture
          (destructuring-bind (u v yaw pitch) gesture
            (cond
              ((eq mode :brush)
               (multiple-value-bind (shape triangles) (model-geometry model width height)
                 (let* ((a (or (caar stroke) x)) (b (or (cadar stroke) y))
                        (smoothing (if (eq kind :move) (/ (second tip) 100) 0))
                        (x (+ (* a smoothing) (* x (- 1 smoothing))))
                        (y (+ (* b smoothing) (* y (- 1 smoothing))))
                        (steps (max 1 (ceiling (abs (complex (- x a) (- y b))) (max 1 (* brush-size (fourth (first tip)) 1/50))))))
                   (loop for i from 1 to steps while (< (length stroke) 4096)
                         for px = (+ a (* (- x a) (/ i steps))) for py = (+ b (* (- y b) (/ i steps)))
                         for hit = (find-if (lambda (row) (point-in-face (second row) px py)) triangles :from-end t)
                         when (and hit (or (not stroke) (/= px a) (/= py b)))
                           do (push (list px py (paint-sample shape hit px py brush-size (parse-color paint) (first tip))) stroke))))
               (when (and stroke (eq kind :up))
                 (replace-model model (shape:paint-surface asset (mapcar #'third (reverse stroke))))))
              ((eq kind :down)
               (multiple-value-bind (shape triangles) (model-geometry model width height)
                 (let ((hit (find-if (lambda (row) (point-in-face (second row) x y)) triangles :from-end t)))
                   (when hit
                     (let ((ids (selected-vertices mode shape triangles hit x y)))
                       (if ids (setf vertices (shape:point-addresses shape ids))
                           (setf selection (shape:anchor-of shape (shape:face-of shape (first hit))))))))))
              ((and (not selection) (not vertices) (not flat))
               (setf aligned nil angle (+ yaw (* .01 (- x u))) tilt (min 1.5 (max -1.5 (+ pitch (* .01 (- y v)))))))
              ((eq kind :up)
               (cond ((and flat selection (> (+ (abs (- u x)) (abs (- v y))) 3))
                      (let ((span (max 1 (- (min width height) 32))))
                        (replace-model model (shape:change-uv asset selection (/ (- x u) span) (/ (- v y) span)))))
                     ((and vertices (> (abs (- v y)) 3)) (change-selection model :up (/ (- v y) 120d0)))
                     ((and selection (> (abs (- v y)) 3)) (model-operation model "pull" (/ (- v y) 120d0)))))))
          (when (eq kind :up) (setf gesture nil stroke nil)))))))

(defun model-brushes (model)
  (let* ((panel (scene-resources (app:root *editor*)))
         (choices (if (panel-project panel) (brush-choices panel)
                      (append '((((9 100 100 12 0) 0) "Round") (((40 20 35 16 0) 18) "Soft") (((22 80 60 28 78) 8) "Chalk"))
                              (loop for item in (resource:resources)
                                    when (and (eq :brush (resource:kind item)) (eq :ready (resource:state item)))
                                      collect (list (resource:value (resource:name item)) (string-capitalize (resource:name item))))))))
    (loop for (a b c) on choices by #'cdddr for row from 0
          collect (apply #'db-row
                         (loop for (tip title) in (remove nil (list a b c)) for i from (* row 3)
                               collect (ui:button title :id (title "surface-brush-~D" i) :on-activate :pick-brush
                                                  :value tip :width :grow :style (if (equal tip (model-session-tip model)) :selected :button)))))))

(defmethod ui:handle-action ((panel mesh-panel) (verb (eql :pick-brush)) event)
  (let ((model (model-work panel)) (tip (ui:event-value event)))
    (setf (model-session-tip model) tip (model-session-brush-size model) (/ (caar tip) 2)
          (model-session-mode model) :brush (model-session-selection model) nil (model-session-vertices model) nil)))

(defun model-material-controls (model)
  (flet ((pick (name key options)
           (db-row (studio-text name "body subtle" 94)
                   (ui:choice (cons '("" "None") options) (slot-value model key)
                              :id (title "model-~(~A~)" key) :on-change :model-parameter :subject key :width :grow))))
    (list (pick "Texture" 'texture
                (loop for resource in (resource:resources) when (member :image (resource:makes resource))
                      collect (string-downcase (resource:name resource))))
          (pick "Shader" 'shader (pic:material-shaders))
          (when (plusp (length (model-session-shader model)))
            (db-row (studio-text "Frequency" "body subtle" 94)
                    (ui:number-field (model-session-frequency model) :id "model-frequency" :on-change :model-parameter
                                     :subject 'frequency :low 1 :high 100 :step 1 :default 8))))))

(defun render-model (model)
  (let* ((asset (model-session-asset model)) (artifact (field asset "artifact"))
         (placed (alexandria:copy-hash-table (if (and (field artifact "marks") (null (field artifact "cornerUV")))
                                                  (shape:edit-mesh asset "unwrap") asset))))
    (setf (gethash "material" placed) (model-material model))
    (model-output model placed)))
