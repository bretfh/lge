(asdf:load-system :lisp-graphics/core)
(let* ((root (make-instance 'lisp-graphics/core:scene))
       (child (lisp-graphics/core:attach root (make-instance 'lisp-graphics/core:node))))
  (lisp-graphics/core:mount root (make-instance 'lisp-graphics/core:headless))
  (unwind-protect
       (progn
         (lisp-graphics/core:drive root :seconds 1/60)
         (lisp-graphics/core:invalidate child)
         (lisp-graphics/core:wait-time root))
    (lisp-graphics/core:unmount root)))
