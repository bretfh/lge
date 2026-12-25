(defpackage #:lisp-graphics/studio
  (:use #:cl)
  (:documentation "Start the native project editor on the main thread.")
  (:import-from #:lisp-graphics/studio/native #:start #:active-buffer)
  (:export #:start #:active-buffer))
