(load "native/save.lisp")
(unless lge2/offline::*reset* (error "Game did not call LGE2/OFFLINE:INSTALL"))
(cl-user::save-embedded lge2/offline::*output* #'lge2/offline:dispatch)
