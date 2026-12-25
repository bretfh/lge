(lisp-graphics/scene:register-kind
 "Beacon" '(("height" 2 0.1 8) ("colour" "#e6a749"))
 :documentation "A solid marker that rises from the ground."
 :field-help '(("height" . "Distance from the base to the tip in scene units."))
 :draw (lambda (actor)
         (let ((h (lisp-graphics/scene:property actor "height")))
           (list (lisp-graphics/scene:block-shape
                  actor 0 (/ h 2) 0 0.4 h 0.4
                  (lisp-graphics/scene:property actor "colour") t)))))
