(defpackage #:lisp-graphics/shared/mix
  (:use #:cl)
  (:documentation "A run of floats between two others, for a page drawing a
stream of them one arrival behind. Written once for both images so the page's
arithmetic can be checked under SBCL.")
  (:export #:mix-floats))
(in-package #:lisp-graphics/shared/mix)

(defun mix-floats (out was now amount n)
  (let ((keep (- 1.0 amount)))
    (dotimes (i n out)
      (setf (aref out i) (+ (* (aref was i) keep) (* (aref now i) amount))))))
