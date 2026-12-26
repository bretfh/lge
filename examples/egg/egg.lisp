(in-package #:egg)

(defun start ()
  (app:run (lambda () (make-instance 'main)) :backend :sdl :title "Egg" :width 420 :height 420))
