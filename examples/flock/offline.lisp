(asdf:load-system :flock)
(in-package #:flock)

;; Sample the live game's heading colours once at export time.
(let ((palette (make-array 768 :element-type '(unsigned-byte 8))))
  (dotimes (i 256)
    (multiple-value-bind (r g b) (%hue (- (* s:+tau+ (/ i 256.0)) s:+pi+))
      (setf (aref palette (* i 3)) (round (* 255 r))
            (aref palette (+ 1 (* i 3))) (round (* 255 g))
            (aref palette (+ 2 (* i 3))) (round (* 255 b)))))
  (lisp-graphics/serve/asset:asset "flock/heading.rgb" palette))

(lisp-graphics/build/miser:export-game
 (make-instance 'flock :count 96) :title "Flock" :initial 96
 :controls "Click grow    Space or R scatter    Esc quit"
 :sources '("simulation.lisp" "player.lisp")
 :files '(("flock/formation" "formation.txt" "text/plain")))
