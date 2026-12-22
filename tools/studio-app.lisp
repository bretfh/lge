(require :asdf)
(let ((*standard-output* *error-output*) (*trace-output* *error-output*))
  (asdf:load-system :lge2/studio-app-tools))
(lge2/studio/app-tools:serve
 (lge2/studio/sessions:connect
  (uiop:ensure-directory-pathname (merge-pathnames (or (uiop:getenv "LGE_STORE") (error "Set LGE_STORE"))))
  (uiop:getenv "LGE_STUDIO_TOKEN")))
