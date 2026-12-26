(defpackage #:lisp-graphics/studio/display
  (:use #:cl #:lisp-graphics/studio/model)
  (:local-nicknames (#:s #:lisp-graphics/scene/display)
                    (#:model #:lisp-graphics/studio/model)))
(in-package #:lisp-graphics/studio/display)

(setf model::*figure-infos* (lambda () (mapcar #'lisp-graphics/scene/rig::rig-data (lisp-graphics/scene/rig:rigs))))

(defmethod model::preview-world ((game s:world-scene))
  (s:live-world game))

(defun with-beside (world)
  (let ((actor (find (selected *work*) (lisp-graphics/scene/document:world-actors world) :key #'lisp-graphics/scene/document:actor-path :test #'equal)) (kind (model::beside *work*)))
    (when (and kind actor (lisp-graphics/scene/rig:rig-of actor) (notany (lambda (each) (search "/beside" (lisp-graphics/scene/document:actor-path each))) (lisp-graphics/scene/document:world-actors world)))
      (setf (lisp-graphics/scene/document:world-actors world) (append (lisp-graphics/scene/document:world-actors world) (list (lisp-graphics/scene/rig:beside actor kind)))))
    world))
(defmethod model::show-world ((game s:world-scene) world play)
  (unless play (with-beside world))
  (setf (s:live-world game) world (s:held-keys game) nil (s:playing game) play
        (s:camera game) (if play (initial) (camera *work*))
        (s:selection game) (if play "" (selected *work*))
        (s:original game) (and (not play) (original *work*))
        (s:review game) (review *work*) (s:dirty game) t))
