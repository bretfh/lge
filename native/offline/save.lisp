(load "native/save.lisp")
(unless lisp-graphics/offline::*reset* (error "Game did not call LISP-GRAPHICS/OFFLINE:INSTALL"))
(cl-user::save-embedded lisp-graphics/offline::*output* #'lisp-graphics/offline:dispatch)
