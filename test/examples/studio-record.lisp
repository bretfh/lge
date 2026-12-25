(let* ((project (lisp-graphics/scene:load-project
                 (asdf:system-relative-pathname :lisp-graphics "examples/courtyard/project.json")))
       (draft (lisp-graphics/studio/core:open-draft project))
       (inputs (lisp-graphics/scene:object "key" "speed" "value" 2))
       (request (lisp-graphics/studio/core:make-request
                 draft "scene/set-property" "main" "west" inputs)))
  (lisp-graphics/studio/core:commit draft request)
  (let* ((record (lisp-graphics/studio/live:record-tool
                  draft 1 "gate-rate" :bindings '((0 "value" "rate"))))
         (text (com.inuoe.jzon:stringify record)))
    (lisp-graphics/studio/live:install-tool (com.inuoe.jzon:parse text))))
