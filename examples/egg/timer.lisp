(in-package #:egg)

(defclass timer ()
  ((length :initarg :length :initform 180 :reader timer-length)
   (left :accessor left)
   (running :initform nil :accessor running)))

(defmethod initialize-instance :after ((timer timer) &key)
  (setf (left timer) (timer-length timer)))

(defun fraction-left (timer) (/ (left timer) (timer-length timer)))
(defun time-text (timer)
  (multiple-value-bind (minutes seconds) (floor (ceiling (left timer)) 60)
    (format nil "~D:~2,'0D" minutes seconds)))

(defun toggle (timer) (setf (running timer) (not (running timer))))
(defun pass (timer seconds)
  (when (running timer)
    (setf (left timer) (max 0 (- (left timer) seconds)))
    (when (zerop (left timer)) (setf (running timer) nil))))
