(defpackage #:lisp-graphics/window
  (:use #:cl)
  (:local-nicknames (#:rt #:lisp-graphics/ui/runtime)
                    #+sbcl (#:ui #:lisp-graphics/ui) #+sbcl (#:p #:lisp-graphics/paint))
  (:documentation "Display a component in an SDL window on the main thread.")
  (:export #:run #+sbcl #:prepare-image))
(in-package #:lisp-graphics/window)

(defun run (component &key (title "Lisp Graphics Environment") (width 1180) (height 740))
  "Display COMPONENT on the main thread until quit. Release window and device
resources on exit. For a headless test use UI:WITH-VIEW."
  (lisp-graphics/window/host:run (rt:make-app :scene component :title title :width width :height height)))

#+sbcl
(defclass sample-form (ui:component) ())

#+sbcl
(defmethod ui:view ((form sample-form))
  (ui:column (list (ui:label "Name")
                   (ui:row (list (ui:text-field "" :id "name" :on-commit :accept)
                                 (ui:button "OK" :id "ok" :on-activate :accept))))))

#+sbcl
(defun prepare-image ()
  "Compile first-use dispatch for native controls before saving an SBCL image."
  (lisp-graphics/implementation:with-float-traps-masked (:invalid :divide-by-zero :overflow :underflow :inexact)
    (let ((host (ui:open-view (make-instance 'sample-form) :width 240 :height 96)))
      (unwind-protect
           (let ((surface (p:make (rt:app-width host) (rt:app-height host))))
             (unwind-protect
                  (progn
                    (setf (rt:app-surface host) surface (rt:app-backend host) host)
                    (ui:send-input host))
               (p:dispose surface)))
        (ui:close-view host))))
  (values))
