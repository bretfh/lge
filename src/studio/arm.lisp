(defpackage #:lisp-graphics/studio/arm
  (:use #:cl #:lisp-graphics/scene/document)
  (:local-nicknames (#:motion #:lisp-graphics/gl/motion) (#:skin #:lisp-graphics/gl/skin) (#:provider #:lisp-graphics/provider) (#:math #:lisp-graphics/shared/math))
  (:documentation "Reaches a wrist to a point, with the engine's own two-bone solver.")
  (:export #:arms))
(in-package #:lisp-graphics/studio/arm)

(defclass arms (provider:provider) () (:default-initargs :name :arms) (:documentation "Wrist reach for any skeleton. Always there."))
(defparameter *operations*
  (list (object "id" "control/reach" "label" "Wrist reach" "version" 1 "implementation" "lisp-graphics/arms/1" "output" "wrist-rotations/1" "frame" "Y-up" "inputMode" "embedded" "inputs" #("chain") "effects" "none" "fields" #())))
(defmethod provider:operations ((arms arms)) *operations*)

(defun chain-pose (rows)
  (let* ((n (length rows)) (skeleton (make-instance 'skin:skeleton :name "chain" :joints (make-array n :initial-element "") :parents (coerce (loop for i below n collect (1- i)) 'vector) :inverses nil :binds nil))
         (pose (motion:pose-buffer skeleton)))
    (loop for row across rows for at from 0 by motion:+joint-floats+
          do (loop for value across row for i from at do (setf (aref pose i) (float value 1f0)))
             (fill pose 1f0 :start (+ at 7) :end (+ at 10)))
    (values skeleton pose)))
(defun place (skeleton pose joint) (multiple-value-bind (x y z) (motion:world-joint skeleton pose joint) (vector x y z)))
(defun turn (skeleton pose joint axis angle)
  (multiple-value-bind (x y z qx qy qz qw) (motion:world-joint skeleton pose joint)
    (declare (ignore x y z))
    (multiple-value-call #'motion:set-world-rotation skeleton pose joint
      (multiple-value-call #'motion::q* (motion::angle-axis (float angle 1f0) (aref axis 0) (aref axis 1) (aref axis 2)) (values qx qy qz qw)))))
(defun bend-towards (skeleton pose upper elbow wrist pole)
  "Turn the arm about the line from shoulder to wrist until the elbow is on the side of POLE."
  (let* ((from (place skeleton pose upper)) (axis (math:v3norm (math:v3- (place skeleton pose wrist) from))))
    (flet ((side (point) (let ((to (math:v3- point from))) (math:v3- to (math:v3scale axis (math:v3dot to axis))))))
      (let ((now (side (place skeleton pose elbow))) (goal (side pole)))
        (when (and (> (math:v3len now) 1e-5) (> (math:v3len goal) 1e-5))
          (turn skeleton pose upper axis (atan (math:v3dot axis (math:v3cross now goal)) (math:v3dot now goal))))))))
(defmethod provider:perform ((arms arms) operation recipe job)
  (declare (ignore job))
  (let* ((chain (field (field recipe "inputs") "chain")) (elbow (field chain "bend")) (upper (1- elbow)) (wrist (1- (length (field chain "joints")))) (parameters (field recipe "parameters")))
    (multiple-value-bind (skeleton pose) (chain-pose (field chain "joints"))
      (multiple-value-bind (x y z qx qy qz qw) (motion:world-joint skeleton pose wrist)
        (let* ((target (map 'vector #'+ (vector x y z) (vector (field parameters "x") (field parameters "y") (field parameters "z")))) (offset (field chain "poleOffset"))
               (pole (map 'vector #'+ (place skeleton pose elbow) (or offset #(0 0 0)))))
          (flet ((single (values) (map 'list (lambda (v) (float v 1f0)) values)))
            (apply #'motion:reach skeleton pose upper elbow wrist (append (single target) (list qx qy qz qw) (single pole)))
            (when offset
              (bend-towards skeleton pose upper elbow wrist (coerce (single pole) 'vector))
              (motion:set-world-rotation skeleton pose wrist qx qy qz qw)))
          (let ((reached (place skeleton pose wrist)))
            (object "recipe" (object "operation" operation "version" 1) "implementation" "lisp-graphics/arms/1" "output" "wrist-rotations/1" "frame" "Y-up"
                    "artifact" (object "rotations" (map 'vector (lambda (joint) (multiple-value-call #'vector (motion::local-rotation pose joint))) (list upper elbow wrist)))
                    "measurements" (object "requested_wrist" target "reachable_wrist" reached "pole" pole
                                           "reach_clamped" (> (math:v3len (math:v3- (map 'vector (lambda (v) (float v 1f0)) target) reached)) 1e-3)))))))))
(provider:register-provider :arms (lambda () (make-instance 'arms)))
