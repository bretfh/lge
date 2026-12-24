;; A saved Studio document tied to the exact revision of the local Jester.
(asdf:load-system :lisp-graphics/scene)
(in-package #:lisp-graphics/scene/document)
(let* ((kind (lisp-graphics/scene:load-rig (uiop:getenv "LGE_RIG")))
       (info (lisp-graphics/scene:rig-info))
       (run (position "run" (field info "clips") :test #'equal))
       (guard (position "guard" (field info "clips") :test #'equal))
       (arm (position "forearm.lead" (field info "joints") :test #'equal))
       (hand (position "hand.lead" (field info "joints") :test #'equal)))
  (assert (and run guard arm hand))
  (flet ((node (id type props &optional (parent "stage"))
           (object "id" id "name" id "type" type "parent" parent "props" props)))
    (let* ((nodes
             (vector (object "id" "stage" "name" "Rehearsal" "type" "Group" "props" (object))
                     (node "floor" "Box" (object "width" 12 "depth" 7 "height" .2 "y" -.2
                                                 "colour" "#32435e" "solid" 0))
                     (node "pivot" "Group" (object "x" -2.3 "z" 1.2 "yaw" 20))
                     (node "runner" kind (object "scale" 4.4 "colour" "#f3a667" "clip" run
                                                 "phase" .2 "rate" 1.2
                                                 "keys" (vector (vector run arm .6 20 -15 35)
                                                                (vector run arm .1 -20 10 0)
                                                                (vector run hand .25 15 0 0)
                                                                (vector guard hand .5 90 0 0)))
                           "pivot")
                     (node "sentry" kind (object "x" 2.3 "z" -1.2 "yaw" 55 "scale" 4.4
                                                 "colour" "#60c6d0" "clip" guard "phase" .5
                                                 "rate" 0 "keys" (vector (vector guard arm .5 0 0 -40))))
                     (node "player" "Player" (object "x" 1 "z" 2.5))))
           (project (object "version" 1 "name" "Rehearsal" "entry" "main"
                            "scenes" (vector (object "id" "main" "name" "Stage" "nodes" nodes)))))
      (with-open-file (out "output/miser/test/rig-project.json" :direction :output :if-exists :supersede)
        (write-string (com.inuoe.jzon:stringify (validate project)) out)))))
