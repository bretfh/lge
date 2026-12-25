(require :asdf)
(asdf:load-system "lisp-graphics/scene")
(let* ((project (lisp-graphics/scene:load-project "examples/courtyard/project.json"))
       (factory (lisp-graphics/scene:project-factory project))
       (host (lisp-graphics/app:run factory :rate 60 :seed 42)))
  (unwind-protect
       (progn
         (lisp-graphics/app:drive host :events '((:key :w)))
         (lisp-graphics/app:drive host :seconds 1/60)
         (lisp-graphics/app:tick host))
    (lisp-graphics/app:stop host)))
