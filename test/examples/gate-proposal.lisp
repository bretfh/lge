(require :asdf)
(asdf:load-system :lisp-graphics/studio-core)
(defun propose-gate (directory)
  "Leave a private gate change for review in the running editor."
  (let* ((store (lisp-graphics/studio/store:open-store directory))
         (draft (lisp-graphics/studio/store:fork store "Faster gate"))
         (edit (lisp-graphics/studio/core:make-request
                draft "scene/set-property" "main" "west"
                (lisp-graphics/scene:object "key" "speed" "value" 2
                                   "unit" "fraction/s"))))
    (multiple-value-bind (receipt candidate)
        (lisp-graphics/studio/core:preview draft edit)
      (declare (ignore receipt))
      (let ((world (lisp-graphics/scene:instantiate candidate)))
        (lisp-graphics/scene:trigger world "west")
        (lisp-graphics/scene:advance world .5)
        (assert (= 1 (lisp-graphics/scene:field
                      (lisp-graphics/scene:actor-state (lisp-graphics/scene:locate world "west"))
                      "amount")))))
    (lisp-graphics/studio/core:commit draft edit)
    (lisp-graphics/studio/store:draft-id draft)))
