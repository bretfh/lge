(in-package #:flock)

(defvar *rng* nil)
(defvar *rows-data* nil)
(defvar *palette* nil)

(defun random-range (lo hi)
  (+ lo (* (- hi lo) (lisp-graphics/shared/rnd:rnd *rng*))))

(defun spill (n)
  (when (> n *cap*) (%grow n))
  (setf *count* n)
  (dotimes (i n)
    (let ((heading (random-range 0.0 lisp-graphics/shared/scalar:+tau+))
          (speed (random-range *min-speed* *max-speed*)))
      (setf (aref *x* i) (random-range 40.0 (- *width* 40.0))
            (aref *y* i) (random-range 40.0 (- *height* 40.0))
            (aref *vx* i) (* speed (cos heading))
            (aref *vy* i) (* speed (sin heading))))))

(defun reset-game (n seed)
  (setf *rng* (lisp-graphics/shared/rnd:make-rng seed) *clock* 0.0
        *palette* (lisp-graphics/offline:asset "flock/heading.rgb"))
  (spill n)
  (let ((mask (lisp-graphics/offline:asset "flock/formation"))
        (spots nil) (x 0) (y 0))
    (loop for byte across mask do
      (case byte
        (10 (incf y) (setf x 0))
        (35 (push (cons x y) spots) (incf x))
        (46 (incf x))))
    (assert spots)
    (dotimes (i n)
      (let ((point (nth (mod i (length spots)) spots)))
        (setf (aref *x* i) (+ 220.0 (* 60.0 (car point)) (random-range -15.0 15.0))
              (aref *y* i) (+ 135.0 (* 48.0 (cdr point)) (random-range -15.0 15.0))
              (aref *vx* i) (random-range -18.0 18.0)
              (aref *vy* i) (random-range 70.0 110.0))))))

(defun advance (seconds)
  (incf *clock* seconds)
  (%bin)
  (dotimes (i *count*) (%steer i seconds))
  (dotimes (i *count*) (%move i seconds)))

(defun tints ()
  (let ((out (make-array *count* :element-type '(unsigned-byte 32))))
    (dotimes (i *count* out)
      (let ((at (* 3 (ash (aref *rows-data* (+ 2 (* 4 i))) -8))))
        (setf (aref out i)
              (logior (ash (aref *palette* at) 16)
                      (ash (aref *palette* (+ 1 at)) 8)
                      (aref *palette* (+ 2 at))))))))

(defun input (key x y)
  (declare (ignore x y))
  (cond ((member key '("KeyR" "Space") :test #'equal) (spill *count*))
        ((equal key "pointer") (spill (min 8000 (round (* 1.5 (max 8 *count*))))))))

(defvar *before* 0.0)
(defun check-input (phase)
  (case phase
    (0 (assert (= (length *palette*) 768))
       (assert (< 620.0 (aref *x* 0) 660.0))
       (setf *before* (aref *x* 0)))
    (1 (assert (/= *before* (aref *x* 0))))
    (3 (assert (= *count* 144)))
    (4 (setf *before* (aref *x* 0)))
    (5 (assert (/= *before* (aref *x* 0))))))

(lisp-graphics/offline:install :reset #'reset-game :advance #'advance :input #'input
                      :count #'count-of :packed (lambda () (setf *rows-data* (packed)))
                      :tints #'tints :check #'check-input)
