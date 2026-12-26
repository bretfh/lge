(defpackage #:egg
  (:use #:cl)
  (:local-nicknames (#:ui #:lisp-graphics/ui)
                    (#:canvas #:lisp-graphics/canvas)
                    (#:core #:lisp-graphics/core)
                    (#:app #:lisp-graphics/app))
  (:export #:start #:main #:timer #:left #:running #:pass #:toggle #:time-text))
