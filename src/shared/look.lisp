(defpackage #:lisp-graphics/shared/look
  (:use #:cl)
  (:import-from #:lisp-graphics/shared/scalar #:wrap-angle #:clamp)
  (:import-from #:lisp-graphics/shared/math #:m4mul #:m4translation #:m4rotation-x #:m4rotation-y)
  (:documentation "The arithmetic a page shares with its server about where it
is looking, written once so that the guess and the answer cannot differ.

A pending look is (SEQ DX DY). SETTLE applies them to a pose in the order they
were sent, wrapping the yaw and clamping the pitch after each one, which is what
a server does with each look as it arrives; a page that folds its unacknowledged
looks this way reaches the pose the server will report, to rounding.")
  (:export #:unacked #:settle #:orbit))
(in-package #:lisp-graphics/shared/look)

(defun unacked (pending acked)
  (remove-if (lambda (entry) (<= (first entry) acked)) pending))

(defun settle (yaw pitch pending yaw-per pitch-per lo hi)
  (let ((y yaw) (p pitch))
    (dolist (entry (reverse pending))
      (setf y (wrap-angle (+ y (* (second entry) yaw-per)))
            p (clamp (+ p (* (third entry) pitch-per)) lo hi)))
    (cons y p)))

(defun orbit (x y z yaw pitch boom shoulder rise)
  (m4mul (m4translation (- shoulder) (- rise) (- boom))
         (m4mul (m4rotation-x (- pitch))
                (m4mul (m4rotation-y (- yaw))
                       (m4translation (- x) (- y) (- z))))))
