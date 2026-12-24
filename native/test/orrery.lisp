(in-package :orrery)
;; The test observes the regular game handlers after the server has applied input.
;; Disable camera auto-rotation to make changes attributable to actual controls.
(defmethod game:setup :after ((g orrery))
  (setf *orbit* 0.0))
(defmethod game:act :after ((g orrery) id what)
  (declare (ignore id))
  (when (and (string= "act" (frame:frame-type what)) (lisp-graphics/wire/scene:act-down what))
    (when (equal (lisp-graphics/wire/scene:act-action what) "higher")
      ;; Harmless GLSL change exercises real registry-driven live recompilation.
      (let ((lisp-graphics/gl/program:*precision*
              (format nil "~a~%// native integration" lisp-graphics/gl/program:*precision*)))
        (reshade))
      (chime :source "test")
      (chime :source "test"))
    (when (equal (lisp-graphics/wire/scene:act-action what) "run")
      (when (and (= *distance* 14) (< (abs (- *eye-height* 6.1)) .001)
                 (< (abs (- *spin* .54)) .001) (= *bodies* 128)
                 (zerop *rate*) (equal (second *last-press*) "more"))
        (pushnew :menu cl-user::*observed*)
        (format t "~&TEST camera zoom height orbit menu pause~%")
        (finish-output)))))
