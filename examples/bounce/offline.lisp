(asdf:load-system :bounce)
(in-package #:bounce)

(defun trajectory ()
  (let ((b (make-body 23.0 485.0 -164.0 112.0 21.0 1.8 0.2 0.5 0.7)))
    (setf (fill-pointer *bodies*) 0)
    (vector-push-extend b *bodies*)
    (dotimes (i 240) (%step b (/ 1.0 *rate*)))
    (packed)))

(let ((game (make-instance 'bounce)))
  (lisp-graphics/build/miser:export-game
   game :title "Bounce" :initial (how-many game)
   :labels '("Gravity off" "Gravity on")
   :controls "Click add    Space gravity    R shuffle    Esc quit"
   :sources '("simulation.lisp" "player.lisp")
   :repl "repl.lisp" :reference #'trajectory :center-click t :replay "LGE-BOUNCE-1"))
