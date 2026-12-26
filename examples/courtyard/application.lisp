(defpackage #:courtyard
  (:use #:cl)
  (:local-nicknames (#:core #:lisp-graphics/core) (#:world #:lisp-graphics/world)
                    (#:app #:lisp-graphics/app) (#:render #:lisp-graphics/render))
  (:export #:start #:make-courtyard #:level))
(in-package #:courtyard)

(defclass courtyard (core:scene)
  ((level :reader level :initarg :level)))

(defparameter *project-source*
  (uiop:read-file-string (asdf:system-relative-pathname "lisp-graphics" "examples/courtyard/project.json"))
  "Save the level with the application. Each scene parses its own copy.")

(defun make-courtyard ()
  "Create an independent courtyard. Press Space to toggle the west gate."
  (make-instance 'courtyard :level (world:make-world (world:parse-project *project-source*))))

(defmethod core:enter ((self courtyard) (host app:context))
  (app:bind-action host :open :key :space))

(defmethod core:handle-event ((self courtyard) (event (eql :open)))
  (world:interact (level self) :target (world:find-actor (level self) "west"))
  (core:invalidate self))

(defmethod core:advance ((self courtyard) seconds)
  (world:advance (level self) :seconds seconds)
  (core:invalidate self))

(defmethod core:next-wakeup ((self courtyard)) 1/60)

(defmethod core:render ((self courtyard) (host app:context))
  (render:draw-world host (level self) :camera :fit))

(defun start ()
  (app:run #'make-courtyard :backend :sdl :title "Courtyard"))
