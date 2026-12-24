(defpackage #:lisp-graphics/test/app-viewers
  (:use #:cl)
  (:local-nicknames (#:app #:lisp-graphics/app) (#:core #:lisp-graphics/core)
                    (#:r #:lisp-graphics/render) (#:audio #:lisp-graphics/audio))
  (:export #:make-root #:departures))
(in-package #:lisp-graphics/test/app-viewers)

(defclass player-test (core:scene)
  ((departures :initform 0 :accessor departures)
   (emitting :initform nil :accessor emitting)))

(defun make-root () (make-instance 'player-test))

(defmethod core:enter ((root player-test) (host app:context))
  (app:bind-action host :ring :key :space)
  (audio:sound "notice" :interval 1000
               :clips (list (make-array 2 :element-type '(unsigned-byte 8) :initial-element 7))))

(defmethod core:handle-event ((root player-test) (action (eql :ring)))
  (let ((viewer (app:current-viewer)))
    (pushnew viewer (emitting root))
    (setf (audio:level :master) .5)
    (audio:play (core:context root) "notice" :viewer viewer :source "shared-button")))

(defmethod core:handle-event ((root player-test) (event cons))
  (when (eq (first event) :key)
    (setf (emitting root) (remove (app:current-viewer) (emitting root)))))

(defun submit-camera (host x width height)
  (let ((matrix #(1 0 0 0 0 1 0 0 0 0 1 0 0 0 0 1)))
    (r:camera host :projection matrix :view matrix :eye (vector x width height))))

(defmethod core:render ((root player-test) (host app:context))
  (submit-camera host 0 0 0))

(defmethod app:render-view ((root player-test) host viewer)
  (assert (eq viewer (app:current-viewer)))
  (when (member viewer (emitting root))
    (audio:emit host "engine" "notice" :position #(1 0 0) :offset 1/4))
  (submit-camera host (app:viewer-id viewer) (app:width viewer) (app:height viewer)))

(defmethod app:viewer-left ((root player-test) host viewer)
  (assert (eq viewer (app:current-viewer)))
  (setf (emitting root) (remove viewer (emitting root)))
  (incf (departures root)))
