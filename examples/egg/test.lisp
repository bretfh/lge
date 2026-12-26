(defpackage #:egg/test
  (:use #:cl)
  (:local-nicknames (#:ui #:lisp-graphics/ui) (#:app #:lisp-graphics/app))
  (:export #:run))
(in-package #:egg/test)

(defun test-timer ()
  (let ((timer (make-instance 'egg:timer :length 61)))
    (assert (equal "1:01" (egg:time-text timer)))
    (egg:pass timer 5)
    (assert (= 61 (egg:left timer)))
    (egg:toggle timer)
    (egg:pass timer 100)
    (assert (zerop (egg:left timer)))
    (assert (not (egg:running timer)))))

(defun test-window ()
  (let* ((timer (make-instance 'egg:timer :length 3))
         (host (app:run (lambda () (make-instance 'egg:main :timer timer)) :width 420 :height 420)))
    (unwind-protect
         (progn
           (app:drive host)
           (ui:click host "start")
           (app:drive host :seconds 1)
           (assert (= 2 (egg:left timer)))
           (app:drive host :events (list (list :key (app:key-code :space) 0)))
           (assert (not (egg:running timer))))
      (app:stop host))))

(defun run ()
  (test-timer)
  (test-window)
  (format t "~&PASS egg~%"))
