(in-package #:lisp-graphics/scene/document)

(defun jester-project (&optional (project (load-project "examples/courtyard/project.json")))
  "Build a private Courtyard variant with the registered Jester rig."
  (let* ((info (lisp-graphics/scene:rig-info))
         (kind (field info "kind"))
         (idle (position "idle" (field info "clips") :test #'equal))
         (run (position "run" (field info "clips") :test #'equal))
         (hand (position "hand.lead" (field info "joints") :test #'equal))
         (scene (find-scene project (field project "entry")))
         (nodes (field scene "nodes"))
         (player (find "player" nodes :test #'equal :key (lambda (a) (field a "id")))))
    (assert (and idle run hand player))
    (setf (gethash "name" project) "Jester Courtyard"
          (gethash "name" player) "Jester"
          (gethash "type" player) kind
          (gethash "props" player)
          (object "x" -2 "z" 2.6 "scale" 1.85 "colour" "#ffb05b" "speed" 4
                  "clip" idle "moveClip" run
                  "keys" (vector (vector idle hand .6 0 14 0) (vector run hand .3 0 0 -12))))
    ;; Close the two open sides of the example floor.
    (dolist (side '(-1 1))
      (let ((id (if (minusp side) "north" "south")))
        (setf nodes (concatenate 'vector nodes
                      (vector (object "type" "Box" "id" id "name" id "parent" "court"
                                      "props" (object "width" 10 "height" .22 "depth" .22
                                                      "z" (* side 3.86) "colour" "#667c99")))))))
    (setf (gethash "nodes" scene) nodes)
    (validate project)))
