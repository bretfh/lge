;; Check the other client against the same source without replacing static/.
(asdf:load-system :bounce)
(setf lge2/build/client:*root* (merge-pathnames "output/miser/browser/" (truename "./"))
      lge2/build/jscl:*dist* (merge-pathnames "jscl-dist/" (lge2/build/client:root)))
(ensure-directories-exist lge2/build/jscl:*dist*)
(lge2/build/jscl:compile-client)
(lge2/build/client:assert-current)
