(in-package #:lisp-graphics/ui/layout)

(defun insidep (p x y)
  (and (<= (placed-x p) x) (< x (+ (placed-x p) (placed-w p)))
       (<= (placed-y p) y) (< y (+ (placed-y p) (placed-h p)))))
(defun rectangle (p) (list (placed-x p) (placed-y p) (placed-w p) (placed-h p)))
(defun intersection-of (a b)
  (destructuring-bind (x y w h) a
    (destructuring-bind (u v i j) b
      (let ((l (max x u)) (top (max y v)) (r (min (+ x w) (+ u i))) (bot (min (+ y h) (+ v j))))
        (when (and (< l r) (< top bot)) (list l top (- r l) (- bot top)))))))
(defun contains-point-p (rect x y)
  (destructuring-bind (a b w h) rect (and (<= a x) (< x (+ a w)) (<= b y) (< y (+ b h)))))

(defvar *matrix* nil)
(defvar *clip* nil)
(defun multiply (m n)
  (destructuring-bind (a b c d e f) m
    (destructuring-bind (g h i j k l) n
      (list (+ (* a g) (* c h)) (+ (* b g) (* d h)) (+ (* a i) (* c j)) (+ (* b i) (* d j)) (+ (* a k) (* c l) e) (+ (* b k) (* d l) f)))))
(defun map-point (matrix x y)
  (if matrix (destructuring-bind (a b c d e f) matrix (values (+ (* a x) (* c y) e) (+ (* b x) (* d y) f))) (values x y)))
(defun invert (matrix)
  (destructuring-bind (a b c d e f) matrix
    (let ((size (- (* a d) (* b c))))
      (unless (zerop size)
        (list (/ d size) (/ (- b) size) (/ (- c) size) (/ a size) (/ (- (* c f) (* d e)) size) (/ (- (* b e) (* a f)) size))))))
(defun map-rectangle (matrix rect)
  (if (null matrix) rect
      (destructuring-bind (x y w h) rect
        (loop for (u v) in `((,x ,y) (,(+ x w) ,y) (,x ,(+ y h)) (,(+ x w) ,(+ y h)))
              for (a b) = (multiple-value-list (map-point matrix u v))
              minimize a into left maximize a into right minimize b into top maximize b into bottom
              finally (return (list left top (- right left) (- bottom top)))))))
(defun matrix-of (p)
  (let* ((steps (s:value (placed-values p) :transform)) (w (placed-w p)) (h (placed-h p))
         (cx (+ (placed-x p) (/ w 2))) (cy (+ (placed-y p) (/ h 2))) (matrix (list 1 0 0 1 cx cy)))
    (loop for (name a b) in steps do
      (setf matrix (multiply matrix (ecase name
                                      (:translate (list 1 0 0 1 (s:used-or a w 0) (s:used-or b h 0)))
                                      (:scale (list a 0 0 b 0 0))
                                      (:rotate (let ((angle (* a pi 1/180))) (list (cos angle) (sin angle) (- (sin angle)) (cos angle) 0 0)))))))
    (multiply matrix (list 1 0 0 1 (- cx) (- cy)))))

(defun groupedp (p)
  (let ((v (placed-values p))) (or (s:value v :transform) (< (s:value v :opacity) 1))))
(defgeneric grouped (backend placed matrix function)
  (:documentation "Paint what FUNCTION paints as one picture, moved by MATRIX and faded by the opacity of PLACED.")
  (:method (backend placed matrix function) (declare (ignore backend placed matrix)) (funcall function)))

(defun in-order (children)
  (if (loop for kid in children always (zerop (s:value (placed-values kid) :z-index))) children
      (stable-sort (copy-list children) #'< :key (lambda (kid) (s:value (placed-values kid) :z-index)))))

(defun inner-clip (p clip)
  (let ((v (placed-values p)))
    (if (eq :visible (s:value v :overflow)) clip
        (let ((left (s:used-or (s:value v :border-left-width) nil 0)) (top (s:used-or (s:value v :border-top-width) nil 0)))
          (intersection-of clip (list (+ (placed-x p) left) (+ (placed-y p) top)
                                      (- (placed-w p) left (s:used-or (s:value v :border-right-width) nil 0))
                                      (- (placed-h p) top (s:used-or (s:value v :border-bottom-width) nil 0))))))))

(defun walk-visible (placed visit &optional (clip (rectangle placed)) parent backend after)
  "Visit in paint order. VISIT receives placement, clipped bounds and parent,
and returns the parent value to pass to children. AFTER is called when they are done."
  (flet ((walk (clip)
           (let* ((visible (intersection-of (rectangle placed) clip)) (*clip* clip)
                  (next (if visible (funcall visit placed visible parent) parent)) (inside (inner-clip placed clip)))
             (when inside
               (dolist (child (in-order (placed-children placed)))
                 (walk-visible child visit inside next backend after)))
             (when (and visible after) (funcall after placed visible)))))
    (if (groupedp placed)
        (let* ((own (when (s:value (placed-values placed) :transform) (matrix-of placed)))
               (back (when own (invert own)))
               (*matrix* (if own (if *matrix* (multiply *matrix* own) own) *matrix*)))
          (when (or back (null own))
            (grouped backend placed own (lambda () (walk (map-rectangle back clip))))))
        (walk clip))))

(defgeneric paint (node backend placed bounds)
  (:documentation "Emit a widget into BACKEND. BOUNDS is the visible part of PLACED."))
(defgeneric deliver (node scene placed event)
  (:documentation "Return true when the widget consumes a normalized input event.")
  (:method ((node wid:node) scene placed event)
    (declare (ignore scene placed event)) nil))

(defun hit (p x y)
  "The front widget under X Y that names a message, or NIL."
  (let ((found nil))
    (walk-visible p (lambda (placed bounds parent)
                      (declare (ignore parent))
                      (let ((node (placed-node placed)))
                        (when (and (wid:widget-on node) (takes-input-p node)
                                   (multiple-value-bind (x y) (if *matrix* (map-point (invert *matrix*) x y) (values x y))
                                     (contains-point-p bounds x y)))
                          (setf found placed)))))
    found))

(defun walk (p function)
  "Call FUNCTION on P and everything under it, parents before children."
  (funcall function p)
  (dolist (k (placed-children p)) (walk k function))
  p)
