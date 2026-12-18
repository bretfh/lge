(require :asdf)
(defvar *native-pipeline* (uiop:getenv "LGE_PIPELINE"))
(asdf:load-system (if *native-pipeline* :lge2/studio-pipeline :lge2/studio))
(load "native/graph.lisp")
(sb-alien:load-shared-object (truename "output/studio-native/build/studio.so"))
(load "native/studio/display.lisp")
(load "native/jester.lisp")
(load "native/studio/editor.lisp")
(unwind-protect
     (progn
       (when *native-pipeline* (uiop:symbol-call :lge2/studio/pipeline :start-configured))
       (sb-int:with-float-traps-masked (:invalid :divide-by-zero :overflow :underflow :inexact)
         (let ((args (uiop:command-line-arguments)))
           (cond ((member "--check" args :test #'equal) (load "native/studio/check.lisp"))
                 ((member "--jester" args :test #'equal)
                  (lge2/studio/native:start :jester t
                    :path (or (uiop:getenv "LGE_JESTER_PROJECT") "output/studio-native/jester/project.json")))
                 (t (lge2/studio/native:start))))))
  (when *native-pipeline* (uiop:symbol-call :lge2/studio/pipeline :stop)))
