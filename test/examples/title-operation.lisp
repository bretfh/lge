(lisp-graphics/studio/core:register-operation
 "garden/title" '(("name" :string)) "Change the garden project title."
 (lambda (project scene node inputs)
   (declare (ignore scene node))
   (let ((old (gethash "name" project))
         (new (gethash "name" inputs)))
     (setf (gethash "name" project) new)
     (values project (lisp-graphics/scene:object "label" "Change title"
                                        "old" old "new" new)))))
