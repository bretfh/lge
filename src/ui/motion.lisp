(defpackage #:lisp-graphics/ui/motion
  (:use #:cl)
  (:local-nicknames (#:p #:lisp-graphics/ui/property) (#:rt #:lisp-graphics/ui/runtime))
  (:export #:move #:moves-p #:moving-p #:ease #:forget-still))
(in-package #:lisp-graphics/ui/motion)

(defclass motion ()
  ((target :initarg :target :accessor target)
   (steps :initform nil :accessor steps)
   (seen :initform 0 :accessor seen))
  (:documentation "Where one widget's style is going, and what has not arrived yet."))
(defstruct going property from to start time easing)

(defgeneric moves-p (backend property)
  (:documentation "Does LGE move PROPERTY on BACKEND itself?")
  (:method (backend property) (declare (ignore backend property)) t))

(defun ease (name at)
  (destructuring-bind (x1 y1 x2 y2)
      (ecase name (:linear '(0 0 1 1)) (:ease '(1/4 1/10 1/4 1)) (:ease-in '(42/100 0 1 1)) (:ease-out '(0 0 58/100 1)) (:ease-in-out '(42/100 0 58/100 1)))
    (flet ((curve (a b u) (let ((v (- 1 u))) (+ (* 3 v v u a) (* 3 v u u b) (* u u u)))))
      (loop with low = 0.0 with high = 1.0 repeat 20
            for u = (/ (+ low high) 2)
            do (if (< (curve x1 x2 u) at) (setf low u) (setf high u))
            finally (return (curve y1 y2 u))))))

(defun shown (app going)
  (let ((at (/ (- (rt::app-clock app) (going-start going)) (going-time going))) (property (going-property going)))
    (if (<= at 0) (going-from going)
        (p:mix property (going-from going) (going-to going) (ease (going-easing going) (float (min 1 at)))))))
(defun arrived-p (app going) (>= (rt::app-clock app) (+ (going-start going) (going-time going))))

(defun concrete (app property value)
  (if (and (eq :color (p:property-kind property)) (keywordp value) (not (eq value :transparent))) (rt:ink app value) value))

(defun timing (transitions property)
  (loop for (name time easing delay) in (reverse transitions) for named = (p:find-style-property name)
        when (or (eq name :all) (eq name (p:property-name property))
                 (and named (p:shorthandp named) (member property (loop for part in (p:expand name (p:property-default named)) collect (p:find-style-property (car part))))))
          return (values time easing delay)))

(defun move (app key values)
  "Replace what is changing in VALUES with where it is now."
  (let ((transitions (p:value values :transition)) (old (gethash key (rt::app-motions app))) (target (copy-seq values)))
    (when (or transitions old)
      (cond
        ((null old) (setf old (setf (gethash key (rt::app-motions app)) (make-instance 'motion :target target))))
        ((rt::app-reduced-motion app) (setf (steps old) nil (target old) target))
        (t (loop for property across (p:longhands) for i from 0
                 for was = (concrete app property (svref (target old) i)) for now = (concrete app property (svref target i))
                 when (and (p:property-animate property) (not (equal was now)))
                   do (multiple-value-bind (time easing delay) (timing transitions property)
                        (let ((running (find property (steps old) :key #'going-property)))
                          (setf (steps old) (remove running (steps old)))
                          (when (and time (plusp time) (moves-p (rt:app-backend app) property))
                            (push (make-going :property property :from (if running (shown app running) was) :to now
                                              :start (+ (rt::app-clock app) delay) :time time :easing easing)
                                  (steps old))))))
           (setf (target old) target)))
      (setf (seen old) (rt:app-frame app)
            (steps old) (remove-if (lambda (going) (arrived-p app going)) (steps old)))
      (dolist (going (steps old)) (setf (svref values (p:property-index (going-property going))) (shown app going))))
    values))

(defun moving-p (app) (or (<= (1- (rt:app-frame app)) (rt::app-playing app)) (loop for motion being the hash-values of (rt::app-motions app) thereis (steps motion))))
(defun forget-still (app)
  (loop for key being the hash-keys of (rt::app-motions app) using (hash-value motion)
        when (< (seen motion) (rt:app-frame app)) do (remhash key (rt::app-motions app))))
