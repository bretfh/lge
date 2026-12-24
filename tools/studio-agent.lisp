(require :asdf)
(let ((*standard-output* *error-output*) (*trace-output* *error-output*))
  (asdf:load-system :lisp-graphics/studio-mcp)
  (when (uiop:getenv "LGE_RIG") (uiop:symbol-call :lisp-graphics/scene :load-rig (uiop:getenv "LGE_RIG"))))

(handler-case
    (let* ((dir (uiop:ensure-directory-pathname (merge-pathnames (or (uiop:getenv "LGE_STORE")
                                                                       (error "LGE_STORE required")))))
           (args (uiop:command-line-arguments)) (action (first args)))
      (cond
        ((equal action "grant")
         (write-line (lisp-graphics/studio/sessions:issue-session dir (or (second args) "Local agent"))))
        ((equal action "revoke") (lisp-graphics/studio/sessions:revoke dir (second args)))
        ((or (null action) (equal action "serve"))
         (lisp-graphics/studio/mcp:serve
          (lisp-graphics/studio/sessions:connect dir (uiop:getenv "LGE_STUDIO_TOKEN"))))
        (t (error "Unknown command"))))
  (error ()
    (format *error-output* "~&Studio session unavailable. Check the project store, grant and expiry.~%")
    (uiop:quit 1)))
