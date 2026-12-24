;; Check the other client against the same source without replacing static/.
(asdf:load-system :bounce)
(setf lisp-graphics/build/client:*root* (merge-pathnames "output/miser/browser/" (truename "./"))
      lisp-graphics/build/jscl:*dist* (merge-pathnames "jscl-dist/" (lisp-graphics/build/client:root)))
(ensure-directories-exist lisp-graphics/build/jscl:*dist*)
(lisp-graphics/build/jscl:compile-client)
(lisp-graphics/build/client:assert-current)
