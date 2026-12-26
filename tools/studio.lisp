(require :asdf)
(defparameter *play* (equal "play" (uiop:getenv "LGE_MODE")))
(asdf:load-system (if *play* :lisp-graphics/browser-scene :lisp-graphics/studio))
(cond (*play*
       (when (uiop:getenv "LGE_RIG") (uiop:symbol-call :lisp-graphics/scene :load-rig (uiop:getenv "LGE_RIG")))
       (unwind-protect (progn (uiop:symbol-call :lisp-graphics/browser-scene :run-project
                                                (or (uiop:getenv "LGE_PROJECT") (asdf:system-relative-pathname :lisp-graphics "output/studio/project.json")))
                              (loop (sleep 60)))
         (when (uiop:symbol-call :lisp-graphics/game/serve :current) (uiop:symbol-call :lisp-graphics/game/serve :stop))))
      (t (uiop:symbol-call :lisp-graphics/studio/native :run-studio '("--browser"))))
