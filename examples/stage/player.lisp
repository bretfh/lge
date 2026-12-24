(in-package #:stage)

(defvar *menu* 3)
(defvar *wave* (lisp-graphics/offline:make-clip (getf lisp-graphics/offline:*scene* :wave)))
(defvar *off* (lisp-graphics/offline:make-clip (getf lisp-graphics/offline:*scene* :off)))
(defvar *matrices* (make-array 80 :element-type 'single-float))

(defun reset-stage (initial seed)
  (declare (ignore initial seed))
  (let ((scene lisp-graphics/offline:*scene*))
    (setf *wide* (getf scene :wide) *high* (getf scene :high)
          *distance* (getf scene :distance) *eye-height* (getf scene :eye-height)
          *orbit* (getf scene :orbit) *spin* 0.0 *clock* 0.0 *menu* 3))
  nil)

(defun button-at (x y)
  (lisp-graphics/offline:button-at *menu* x y))

(defun input (kind x y)
  (cond ((equal kind "action")
         (fly (nth x (getf lisp-graphics/offline:*scene* :actions))))
        ((equal kind "look") (look x))
        ((equal kind "pointer")
         (let ((bit (button-at x y)))
           (when bit
             (setf *menu* (logxor *menu* bit)
                   *orbit* (if (logbitp 0 *menu*) (getf lisp-graphics/offline:*scene* :orbit) 0.0)))))))

(defun frame-matrices ()
  (multiple-value-bind (view projection) (view-matrices)
    (replace *matrices* view)
    (replace *matrices* projection :start1 16))
  (lisp-graphics/offline:sample-pose (if (logbitp 1 *menu*) *wave* *off*) *clock* *matrices* 32))

(lisp-graphics/offline:install-graph
 :reset #'reset-stage :advance (lambda (dt) (incf *clock* dt))
 :page (lambda () *menu*) :input #'input :matrices #'frame-matrices
 :streams (list (lambda () (lisp-graphics/offline:hud-rows *clock*))))
