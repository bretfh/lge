;;; Illustration rendering is shared by Studio and the standalone application.
(in-package #:lisp-graphics/ui)

(defun blend-pixel (dst src opacity mode)
  (if (or (null dst) (and (= opacity 100) (eq mode :normal))) src
      (loop for bit in '(16 8 0)
            for a = (ldb (byte 8 bit) dst) for b = (ldb (byte 8 bit) src)
            for v = (ecase mode
                      (:normal b)
                      (:multiply (round (* a b) 255))
                      (:screen (- 255 (round (* (- 255 a) (- 255 b)) 255))))
            sum (ash (round (+ (* opacity v) (* (- 100 opacity) a)) 100) bit))))

(defun stroke-row (line y points size color)
  "Intersect a stroke with one scanline. NIL cuts a hole in this layer."
  (let ((r (floor size 2)))
    (labels ((disk (x v)
               (let ((square (- (* r r) (expt (- y v) 2))))
                 (when (>= square 0)
                   (let* ((dx (isqrt square)) (left (max 0 (- x dx)))
                          (right (min (length line) (+ x dx 1))))
                     (when (< left right) (fill line color :start left :end right))))))
             (segment (x y1 u y2)
               (when (<= (- (min y1 y2) r) y (+ (max y1 y2) r))
                 (let* ((dx (- u x)) (dy (- y2 y1)) (steps (max 1 (abs dx) (abs dy))))
                   (loop for i from 0 to steps do
                     (disk (+ x (round (* i dx) steps)) (+ y1 (round (* i dy) steps))))))))
      (disk (first points) (second points))
      (loop for (x v u w) on points by #'cddr while u do (segment x v u w)))))

(defun layer-row (layer y row)
  (fill row nil)
  (let* ((x (getf layer :x)) (v (- y (getf layer :y)))
         (w (getf layer :width)) (h (getf layer :height)) (color (getf layer :color)))
    (when (<= 0 v (1- h))
      (case (getf layer :kind)
        ((:rectangle :ellipse)
         (let* ((inset (if (eq (getf layer :kind) :rectangle) 0
                           (round (* w .5 (- 1 (sqrt (- 1 (expt (/ (- (* 2 v) h -1) h) 2))))))))
                (a (max 0 (+ x inset))) (b (min (length row) (- (+ x w) inset))))
           (when (< a b) (fill row color :start a :end b))))))
    (loop for (ink size . points) in (getf layer :marks) do
      (stroke-row row v (if (zerop x) points
                           (loop for (a b) on points by #'cddr collect (+ x a) collect b))
                  size ink))))

(defun composite (design)
  "Flatten visible layers to UI:PICTURE rectangles. Clip to the silhouette of
the layer below. Only scanlines and the compressed result are kept in memory."
  (let* ((width (getf design :width))
         (pixels (make-array width)) (mask (make-array width)) (row (make-array width))
         (previous (make-hash-table :test #'equal)) (result nil))
    (dotimes (y (getf design :height))
      (fill pixels nil) (fill mask nil)
      (loop for layer in (getf design :layers)
            for opacity = (getf layer :opacity) do
        (if (and (getf layer :visible) (plusp opacity))
            (progn
              (layer-row layer y row)
              (dotimes (x width)
                (let ((rgb (and (or (not (getf layer :clip)) (aref mask x)) (aref row x))))
                  (setf (aref mask x) rgb)
                  (when rgb
                    (setf (aref pixels x) (blend-pixel (aref pixels x) rgb opacity (getf layer :blend)))))))
            (fill mask nil)))
      (let ((current (make-hash-table :test #'equal)))
        (loop with x = 0 while (< x width) do
          (let ((start x) (rgb (aref pixels x)))
            (loop while (and (< x width) (eql rgb (aref pixels x))) do (incf x))
            (when rgb
              (let* ((key (list start x rgb)) (old (gethash key previous)))
                (if old (incf (fourth old)) (push (list start y (- x start) 1 rgb) result))
                (setf (gethash key current) (or old (car result)))))))
        (setf previous current)))
    (nreverse result)))
