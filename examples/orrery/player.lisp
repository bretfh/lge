(in-package #:orrery)
(defvar *rng* nil)
(defvar *columns* nil)
(defvar *rows* nil)
(defvar *matrices* (make-array 32 :element-type 'single-float))
(defun body-count () (1+ *bodies*))

(defun populate (n)
  (setf *bodies* n
        *columns* (loop repeat 8 collect (make-array (1+ n) :element-type 'single-float
                                                            :initial-element 0.0))
        *rows* (make-array (* 8 (1+ n)) :element-type 'single-float :initial-element 0.0))
  (let ((i 0))
    (populate-rows n
      (lambda (radius speed phase lean ring size red green blue warm)
        (loop for column in *columns* for value in (list radius speed phase lean ring)
              do (setf (aref column i) (float value 1.0)))
        (let ((at (* 8 i)))
          (setf (aref *rows* (+ at 3)) red (aref *rows* (+ at 4)) green
                (aref *rows* (+ at 5)) blue (aref *rows* (+ at 6)) size
                (aref *rows* (+ at 7)) warm))
        (incf i))
      (lambda (limit) (* limit (lisp-graphics/shared/rnd:rnd *rng*)))))
  (apply #'advance-columns 0.0 (body-count) *columns*)
  nil)

(defun knob (name value)
  (ecase name
    (:distance (setf *distance* value))
    (:eye-height (setf *eye-height* value))
    (:rate (setf *rate* value))
    (:bodies (populate value))))

(defun reset-orrery (initial seed)
  (setf *rate* 1.0 *distance* 15.0 *eye-height* 5.5 *clock* 0.0 *spin* 0.0
        *sounding* t *chimes* 0 *rng* (lisp-graphics/shared/rnd:make-rng seed))
  (populate initial))

(defun chime (&key source)
  (when *sounding*
    (incf *chimes*)
    (lisp-graphics/offline:play "chime" (if (integerp source) source 0))))

(defun advance (seconds)
  (incf *clock* seconds)
  (dolist (i (apply #'advance-columns seconds (body-count) *columns*))
    (chime :source i)))

(defun page () (+ (if (plusp *rate*) 1 0) (if *sounding* 2 0)))

(defun input (kind x y)
  (cond ((equal kind "action") (fly (nth x (getf lisp-graphics/offline:*scene* :actions))))
        ((equal kind "look") (turn x))
        ((equal kind "pointer")
         (let ((id (lisp-graphics/offline:button-at (page) x y)))
           (when id (%pressed id))))))

(defun frame-matrices ()
  (multiple-value-bind (view projection) (view-matrices)
    (replace *matrices* view)
    (replace *matrices* projection :start1 16))
  *matrices*)

(defun body-rows ()
  (destructuring-bind (px py pz) (nthcdr 5 *columns*)
    (loop for i below (body-count) for at from 0 by 8
          do (setf (aref *rows* at) (aref px i)
                   (aref *rows* (+ 1 at)) (aref py i)
                   (aref *rows* (+ 2 at)) (aref pz i))))
  *rows*)

(lisp-graphics/offline:install-graph
 :reset #'reset-orrery :advance #'advance :input #'input :page #'page
 :matrices #'frame-matrices
 :streams (list #'body-rows (lambda () (lisp-graphics/offline:hud-rows *clock* (body-count) *chimes*))))
