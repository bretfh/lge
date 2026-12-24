(in-package #:bounce)

(defun reset-game (n seed)
  (setf *rng* (lisp-graphics/shared/rnd:make-rng seed) *clock* 0.0 *gravity* +default-gravity+)
  (spill n))

(defun input (key x y)
  (unless (and (string= key "pointer") (>= (length *bodies*) 16384))
    (%apply (list key (float x 1.0) (float y 1.0)))))

(defun check-trajectory ()
  (let ((b (make-body 23.0 485.0 -164.0 112.0 21.0 1.8 0.2 0.5 0.7)))
    (setf (fill-pointer *bodies*) 0)
    (vector-push-extend b *bodies*)
    (dotimes (i 240) (advance (/ 1.0 *rate*)))
    (map '(simple-array single-float (*)) (lambda (x) (float x 1.0)) (packed))))

(defvar *first* nil)
(defun check-input (phase)
  (case phase
    (0 (setf *first* (body-r (aref *bodies* 0))))
    (1 (assert (/= *first* (body-r (aref *bodies* 0)))))
    (2 (assert (zerop *gravity*)))
    (3 (assert (= (length *bodies*) 25)))
    (4 (assert (= *gravity* +default-gravity+)))
    (5 (assert (< (abs (- *clock* 2.0)) 0.001)))))

(lisp-graphics/offline:install :reset #'reset-game :advance #'advance :input #'input
                      :count (lambda () (length *bodies*)) :packed #'packed :tints #'tints
                      :label (lambda () (if (zerop *gravity*) 0 1))
                      :probe #'check-trajectory :check #'check-input)
