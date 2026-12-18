(require :asdf)
(asdf:load-system :lge2/studio-pipeline)
(asdf:load-system :lge2/miser)
(load "native/graph.lisp")
(load "native/studio/display.lisp")
(load "native/jester.lisp")
(load "native/studio/editor.lisp")
(in-package #:lge2/studio/native)

(defun run-studio (args)
  (let ((pipeline (uiop:getenv "LGE_PIPELINE")))
    (unwind-protect
         (progn
           (when pipeline (lge2/studio/pipeline:start-configured))
           (sb-int:with-float-traps-masked (:invalid :divide-by-zero :overflow :underflow :inexact)
             (cond ((member "--check" args :test #'equal) (load "native/studio/check.lisp"))
                   ((member "--jester" args :test #'equal)
                    (start :jester t :path (or (uiop:getenv "LGE_JESTER_PROJECT")
                                               (merge-pathnames "jester/project.json" *studio-dir*))))
                   (t (start :path (or (uiop:getenv "LGE_PROJECT")
                                       (merge-pathnames "project.json" *studio-dir*)))))))
      (when pipeline (lge2/studio/pipeline:stop)))))

(let ((args (uiop:command-line-arguments)))
  (if (member "--package" args :test #'equal)
      (load "native/studio/package.lisp")
      (progn
        (host:load-shared-object (truename "output/studio-native/build/studio.so"))
        (run-studio args))))
