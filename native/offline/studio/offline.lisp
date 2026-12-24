(asdf:load-system :lisp-graphics/scene)
(defpackage #:lisp-graphics/build/studio-player
  (:use #:cl #:lisp-graphics/scene/document #:lisp-graphics/scene/play)
  (:local-nicknames (#:rig #:lisp-graphics/scene/rig) (#:skin #:lisp-graphics/gl/skin)
                    (#:display #:lisp-graphics/scene/display) (#:view #:lisp-graphics/wire/view)))
(in-package #:lisp-graphics/build/studio-player)

(defun active-clips (actor)
  (cons (property actor "clip") (when (player-p actor) (list (property actor "moveClip")))))

(defun actor-record (a)
  ;; Ship the expanded entry world only. Keep references by path, including
  ;; forward event links. Generator inputs and Studio history stay behind.
  (list (actor-path a) (actor-kind a)
        (when (actor-parent a) (actor-path (actor-parent a)))
        (when (actor-target a) (actor-path (actor-target a)))
        (loop for key in (sort (alexandria:hash-table-keys (actor-properties a)) #'string<)
              for value = (property a key)
              append (list key (if (equal key "keys")
                                   (let ((indices (active-clips a)))
                                     (remove-if-not (lambda (row) (member (aref row 0) indices)) value))
                                   value)))
        (when (actor-asset a)
          (let ((artifact (field (actor-asset a) "artifact")))
            (list "positions" (field artifact "positions")
                  "indices" (field artifact "indices")
                  "colliders" (field artifact "colliders" #()))))))

(defun empty-draw (pass mesh layout)
  (view:draws :pass pass :mesh mesh :layout layout :instances 0
              :data (make-array 0 :element-type '(unsigned-byte 8))))

(defun moving-mesh-p (actor)
  (and (actor-asset actor)
       (loop for up = (actor-parent actor) then (actor-parent up) while up
             thereis (player-p up))))

(defun figure-data (figures)
  (when figures
    (let* ((clips (rig::rig-data-clips display:*rig*))
           (indices (remove-duplicates (loop for a in figures append (active-clips a)))))
      (format t "~&Embedding ~D of ~D animation clips for ~D figure~:P~%"
              (length indices) (length clips) (length figures))
      (list :rig (field (rig:rig-info) "kind")
            :figures (mapcar #'actor-path figures)
            :clips (loop for i in indices
                         collect (cons i (lisp-graphics/build/export:clip-data (aref clips i))))
            :palettes (loop for slot in rig::*slots* for a in figures
                            collect (list (lisp-graphics/wire/pose:palette-texture slot)
                                          (skin:joint-count (skin:skeleton-named slot)) :affine))))))

(defun export-world (game declarations)
  (let* ((world (display:live-world game))
         (actors (world-actors world))
         (figures (rig:figures world))
         (blocks (1+ (length (shapes world))))
         (facets (loop for a in actors when (actor-asset a) sum (/ (length (mesh-indices a)) 3))))
    (when (> blocks 65536) (error "Too many block instances: ~D" blocks))
    (lisp-graphics/build/export:bundle-graph declarations
      (append (list (empty-draw "objects" "unit" "units")
                    (empty-draw "surfaces" "facet" "surface-data"))
              (loop for slot in rig::*slots* for a in figures
                    append (list (skin:skeleton-frame (skin:skeleton-named slot))
                                 (empty-draw slot "figure" "figures")))))
    (format t "~&Studio entry scene, ~D actors, ~D blocks, ~D triangles~%"
            (length actors) blocks facets)
    (append (figure-data figures)
            (list :width 1280 :height 800 :physical-keys t :test :studio
                  :camera (display:camera game) :actors (mapcar #'actor-record actors)
                  :blocks blocks :facets facets :moving-mesh (some #'moving-mesh-p actors)
                  :streams (append '(("objects" "unit" :f32) ("surfaces" "facet" :f32))
                                   (loop for slot in rig::*slots* for a in figures
                                         collect (list slot "figure" :f32)))))))

(let ((path (uiop:getenv "LGE_RIG")))
  (when (and path (plusp (length path))) (rig:load-rig path)))

(let* ((project (load-project (uiop:getenv "PROJECT")))
       (world (instantiate project))
       (display:*rig* (and (rig:figures world) display:*rig*))
       (game (make-instance 'display:scene-game :world world)))
  (lisp-graphics/build/miser:export-game
   game :title (field project "name")
   :controls "WASD walk    E use    R restart    Right drag orbit    Up/Down zoom    Esc quit"
   :graph (lambda (declarations) (export-world game declarations))
   :sources (if display:*rig* '("player.lisp" "rig.lisp") '("player.lisp"))))
