(in-package #:cl-user)
(defun reset-test (count seed)
  (declare (ignore count seed))
  (let ((pixels (lge2/offline:asset "texture/tiles")))
    (assert (= 699008 (length pixels)))
    (assert (eq pixels (lge2/offline:asset "alias")))
    (assert (zerop (length (lge2/offline:asset "empty"))))))

(lge2/offline:install
 :reset #'reset-test :advance (constantly nil) :input (constantly nil)
 :count (constantly 1) :packed (constantly #(32768 32768 32768 48))
 :tints (constantly #(#x52eeee)))
