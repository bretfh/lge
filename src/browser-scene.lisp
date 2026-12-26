(defpackage #:lisp-graphics/browser-scene
  (:use #:cl #:lisp-graphics/scene #:lisp-graphics/scene/display)
  (:documentation "Serve a project over HTTP or specialize BROWSER-GAME for a networked preview.")
  (:local-nicknames (#:game #:lisp-graphics/game/protocol) (#:serve #:lisp-graphics/game/serve)
                    (#:sock #:lisp-graphics/serve/socket) (#:view #:lisp-graphics/wire/view)
                    (#:pose #:lisp-graphics/wire/pose) (#:skin #:lisp-graphics/gl/skin))
  (:import-from #:lisp-graphics/scene/display #:begin-sample #:*sample-id* #:advance-world
                #:view-frame #:draw-frame #:surface-frame #:picture-frame #:surface-changed-p #:key-change
                #:observer #:observed)
  (:import-from #:lisp-graphics/scene/rig #:*slots* #:figure-frame #:figures)
  (:export #:browser-game #:ensure-client #:run-project))
(in-package #:lisp-graphics/browser-scene)

(defclass browser-game (scene-game) ()
  (:documentation "A scene game that broadcasts camera, geometry and pose updates."))

(defun rig-frames (g id)
  "Send the current pose and placement of each visible figure. Supply a
client ID to initialize that viewer, or NIL to broadcast a frame."
  (let* ((world (live-world g)) (actors (figures world)))
    (flet ((send (frame key)
             (if id (sock:send-to id frame :key key) (sock:broadcast frame :key key))))
      (loop for slot in *slots* for a = (pop actors)
            for count = (skin:joint-count (skin:skeleton-named slot)) do
        (when id
          (send (skin:skeleton-frame (skin:skeleton-named slot))
                (concatenate 'string "skeleton/" slot)))
        (when a
          (let ((palette (figure-palette a world (original g))))
            (when (observer g) (funcall (observer g) g :palette (cons slot palette)))
            (send (observed (pose:pose :skeleton slot :clip "source" :joints count
                                  :palette (pose:pack-palette palette count)) slot)
                  (concatenate 'string "pose/" slot))))
        (send (observed (figure-frame g a slot) slot) (view:draws-key slot "figure"))))))

(defmethod game:greet ((g browser-game) id)
  (call-next-method)
  (bordeaux-threads:with-lock-held ((scene-lock g))
    (let ((*sample-id* (begin-sample g)))
      (sock:send-to id (view:grab :lock nil))
      (sock:send-to id (view-frame g) :key view:+view-key+)
      (sock:send-to id (surface-frame g) :key (view:draws-key "surfaces" "facet"))
      (sock:send-to id (picture-frame g) :key (view:draws-key "pictures" "facet"))
      (when *rig* (rig-frames g id))
      (sock:send-to id (draw-frame g) :key (view:draws-key "objects" "unit")))))

(defmethod game:tick ((g browser-game) seconds)
  (bordeaux-threads:with-lock-held ((scene-lock g))
    (advance-world g seconds)
    (when (or (dirty g) (playing g))
      (let ((*sample-id* (begin-sample g)))
        (unless (and (eq (dirty g) :pose) (null *sample-id*))
          (when (dirty g) (sock:broadcast (view-frame g) :key view:+view-key+))
          (when (or (surface-changed-p g) (dirty g))
            (sock:broadcast (surface-frame g) :key (view:draws-key "surfaces" "facet")))
          (when (some #'lisp-graphics/scene/picture:picture-of (world-actors (live-world g)))
            (sock:broadcast (picture-frame g) :key (view:draws-key "pictures" "facet")))
          (sock:broadcast (draw-frame g) :key (view:draws-key "objects" "unit")))
        (when *rig* (rig-frames g nil))))
    (setf (dirty g) nil)))

(defmethod game:act ((g browser-game) id frame)
  (declare (ignore id))
  (when (equal "act" (lisp-graphics/wire/frame:frame-type frame))
    (bordeaux-threads:with-lock-held ((scene-lock g))
      (when (playing g)
        (key-change g (lisp-graphics/wire/scene:act-name frame) (lisp-graphics/wire/scene:act-down frame))))))

(defun ensure-client ()
  "Build the scene browser client if missing or stale. This sets the client
build root to output/scene-client/ under the LGE system directory."
  (setf lisp-graphics/build/client:*root* (asdf:system-relative-pathname :lisp-graphics "output/scene-client/"))
  (when (or (lisp-graphics/build/client:stale-sources)
            (not (probe-file (merge-pathnames "static/jscl.js" (lisp-graphics/build/client:root)))))
    (lisp-graphics/build/jscl:compile-client)))

(defun run-project (path &key (port 8391))
  "Load PATH and serve its entry scene on PORT, normally 8391. Call in a
fresh Lisp image after registering any required kinds and rig. The game
runs without Studio or generator providers. Stop it with LISP-GRAPHICS/GAME/SERVE:STOP."
  (when (serve:current) (error "Run this project in a fresh Lisp image"))
  (let ((world (instantiate (load-project path))))
    (ensure-client)
    (serve:start 'browser-game :name "LGE Scene" :port port :world world)))
