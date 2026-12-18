(require :asdf)
(let ((*standard-output* *error-output*) (*trace-output* *error-output*))
  (asdf:load-system :lge2/studio-mcp)
  (when (uiop:getenv "LGE_RIG") (uiop:symbol-call :lge2/scene :load-rig (uiop:getenv "LGE_RIG"))))

(handler-case
    (let* ((dir (uiop:ensure-directory-pathname (merge-pathnames (or (uiop:getenv "LGE_STORE")
                                                                       (error "LGE_STORE required")))))
           (args (uiop:command-line-arguments)) (action (first args)))
      (cond
        ((equal action "grant")
         (write-line (lge2/studio/sessions:issue-session dir (or (second args) "Local agent"))))
        ((equal action "revoke") (lge2/studio/sessions:revoke dir (second args)))
        ((or (null action) (equal action "serve"))
         (lge2/studio/mcp:serve
          (lge2/studio/sessions:connect dir (uiop:getenv "LGE_STUDIO_TOKEN"))))
        (t (error "Unknown command"))))
  (error ()
    (format *error-output* "~&Studio session unavailable. Check the project store, grant and expiry.~%")
    (uiop:quit 1)))
