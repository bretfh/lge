(defpackage #:lisp-graphics/studio/display
  (:use #:cl #:lisp-graphics/studio/model)
  (:local-nicknames (#:s #:lisp-graphics/scene/display)
                    (#:model #:lisp-graphics/studio/model)))
(in-package #:lisp-graphics/studio/display)

(setf model::*figure-infos* (lambda () (mapcar #'lisp-graphics/scene/rig::rig-data (lisp-graphics/scene/rig:rigs))))

(defmethod model::preview-world ((game s:world-scene))
  (s:live-world game))

(defmethod model::show-world ((game s:world-scene) world play)
  (setf (s:live-world game) world (s:held-keys game) nil (s:playing game) play
        (s:camera game) (if play (initial) (camera *work*))
        (s:selection game) (if play "" (selected *work*))
        (s:original game) (and (not play) (original *work*))
        (s:review game) (review *work*) (s:dirty game) t))
