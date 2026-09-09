(defpackage #:lge2/shared/look
  (:use #:cl)
  (:import-from #:lge2/shared/scalar #:wrap-angle #:clamp)
  (:documentation "The arithmetic a page shares with its server about where it
is looking, written once so that the guess and the answer cannot differ.

A pending look is (SEQ DX DY). SETTLE applies them to a pose in the order they
were sent, wrapping the yaw and clamping the pitch after each one, which is what
a server does with each look as it arrives; a page that folds its unacknowledged
looks this way reaches the pose the server will report, to rounding.")
  (:export #:unacked #:settle))
(in-package #:lge2/shared/look)

(defun unacked (pending acked)
  (remove-if (lambda (entry) (<= (first entry) acked)) pending))

(defun settle (yaw pitch pending yaw-per pitch-per lo hi)
  (let ((y yaw) (p pitch))
    (dolist (entry (reverse pending))
      (setf y (wrap-angle (+ y (* (second entry) yaw-per)))
            p (clamp (+ p (* (third entry) pitch-per)) lo hi)))
    (cons y p)))
