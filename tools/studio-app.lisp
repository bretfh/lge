(require :asdf)
(let ((*standard-output* *error-output*) (*trace-output* *error-output*))
  (asdf:load-system :lisp-graphics/studio-app-tools))
(lisp-graphics/studio/app-tools:serve
 (lisp-graphics/studio/sessions:connect
  (uiop:ensure-directory-pathname (merge-pathnames (or (uiop:getenv "LGE_STORE") (error "Set LGE_STORE"))))
  (uiop:getenv "LGE_STUDIO_TOKEN")))
