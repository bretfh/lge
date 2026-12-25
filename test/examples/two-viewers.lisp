(require :asdf)
(asdf:load-system "lisp-graphics/app")
(defpackage #:viewer-example
  (:use #:cl)
  (:local-nicknames (#:core #:lisp-graphics/core) (#:app #:lisp-graphics/app)))
(in-package #:viewer-example)

(defclass match-scene (core:scene)
  ((last-player :accessor last-player :initform nil)
   (score :accessor score :initform 0)))

(defmethod core:enter ((scene match-scene) (host app:context))
  (app:bind-action host :score :key :space))

(defmethod core:handle-event ((scene match-scene) (action (eql :score)))
  (setf (last-player scene) (app:viewer-id (app:current-viewer)))
  (incf (score scene)))

(let ((host (app:run (lambda () (make-instance 'match-scene))
                     :viewports '((640 480) (960 540)))))
  (unwind-protect
       (let ((second-player (second (app:viewers host))))
         (app:drive host :viewer second-player :events '((:key :space)) :seconds 1/60)
         (list (last-player (app:root host)) (score (app:root host)) (app:tick host)))
    (app:stop host)))
