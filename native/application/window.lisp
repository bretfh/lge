(defpackage #:lisp-graphics/window
  (:use #:cl)
  (:local-nicknames (#:rt #:lisp-graphics/ui/runtime))
  (:documentation "Display a component in an SDL window on the main thread.")
  (:export #:run))
(in-package #:lisp-graphics/window)

(defun run (component &key (title "Lisp Graphics Environment") (width 1180) (height 740))
  "Display COMPONENT on the main thread until quit. Release window and device
resources on exit. For a headless test use UI:WITH-VIEW."
  (lisp-graphics/window/host:run (rt:make-app :scene component :title title :width width :height height)))
