(asdf:load-system :lisp-graphics/browser-studio)
(let* ((project (lisp-graphics/scene:load-project
                 (asdf:system-relative-pathname :lisp-graphics "examples/courtyard/project.json")))
       (adapter (lisp-graphics/studio/transport:scene-adapter project "main"))
       (run (lisp-graphics/studio/replay:start adapter
              (lisp-graphics/studio/objects:content-id project) :stride 10)))
  (dotimes (i 60)
    (lisp-graphics/studio/replay:append-step run (/ 1.0 120)
      (if (zerop i) (lisp-graphics/scene:object "trigger" "west") (lisp-graphics/scene:object))))
  (let ((other (lisp-graphics/studio/replay:branch run 22 (lisp-graphics/scene:object "trigger" "east"))))
    (lisp-graphics/studio/replay:seek other 41)
    (lisp-graphics/scene:field (lisp-graphics/studio/replay:compare-runs run other) "firstDivergence")))
