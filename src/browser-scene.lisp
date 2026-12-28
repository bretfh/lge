(defpackage #:lisp-graphics/browser-scene
  (:use #:cl #:lisp-graphics/scene #:lisp-graphics/scene/display)
  (:documentation "Serve a project over HTTP or specialize BROWSER-GAME for a networked preview.")
  (:local-nicknames (#:game #:lisp-graphics/game/protocol) (#:serve #:lisp-graphics/game/serve)
                    (#:sock #:lisp-graphics/serve/socket) (#:view #:lisp-graphics/wire/view)
                    (#:pose #:lisp-graphics/wire/pose) (#:skin #:lisp-graphics/gl/skin))
  (:import-from #:lisp-graphics/scene/display #:advance-world
                #:view-frame #:draw-frames #:surface-frames #:picture-frames #:surface-changed-p #:key-change)
  (:import-from #:lisp-graphics/scene/rig #:rigs #:figure-frames #:figures #:figures-palette #:declare-figures #:rig-stream #:rig-kind #:rig-skeleton)
  (:export #:browser-game #:ensure-client #:run-project))
(in-package #:lisp-graphics/browser-scene)

(defclass browser-game (scene-game) ()
  (:documentation "A scene game that broadcasts camera, geometry and pose updates."))

(defun send-draws (frames mesh id)
  "Send FRAMES, pairs of a pass and its draws of MESH, to the client ID or to everyone when it is NIL."
  (loop for (pass . frame) in frames for key = (view:draws-key pass mesh)
        do (if id (sock:send-to id frame :key key) (sock:broadcast frame :key key))))

(defun rig-frames (g id)
  "Send the current poses and placements of the figures of every model. Supply a
client ID to initialize that viewer, or NIL to broadcast a frame."
  (let ((world (live-world g)))
    (flet ((send (frame key)
             (if id (sock:send-to id frame :key key) (sock:broadcast frame :key key))))
      (dolist (rig (rigs))
        (let* ((count (length (figures world rig))) (stream (rig-stream rig)) (kind (rig-kind rig))
               (joints (* count (skin:joint-count (rig-skeleton rig)))) (changed (declare-figures rig count)))
          (when (plusp count)
            (when (or id changed)
              (send (pose:skeleton :name stream :joints joints :names #()) (concatenate 'string "skeleton/" stream)))
            (let ((palette (figures-palette rig world (original g))))
              (send (pose:pose :skeleton stream :clip "source" :joints joints :palette (pose:pack-palette palette joints))
                    (concatenate 'string "pose/" stream))))
          (send-draws (figure-frames g rig) kind id))))))

(defmethod game:greet ((g browser-game) id)
  (call-next-method)
  (bordeaux-threads:with-lock-held ((scene-lock g))
    (progn
      (sock:send-to id (view:grab :lock nil))
      (sock:send-to id (view-frame g) :key view:+view-key+)
      (send-draws (surface-frames g) "facet" id)
      (send-draws (picture-frames g) "facet" id)
      (rig-frames g id)
      (send-draws (draw-frames g) "unit" id))))

(defmethod game:tick ((g browser-game) seconds)
  (bordeaux-threads:with-lock-held ((scene-lock g))
    (advance-world g seconds)
    (when (or (dirty g) (playing g))
      (progn
        (unless (eq (dirty g) :pose)
          (when (dirty g) (sock:broadcast (view-frame g) :key view:+view-key+))
          (when (or (surface-changed-p g) (dirty g))
            (send-draws (surface-frames g) "facet" nil))
          (when (some #'lisp-graphics/scene/picture:picture-of (world-actors (live-world g)))
            (send-draws (picture-frames g) "facet" nil))
          (send-draws (draw-frames g) "unit" nil))
        (rig-frames g nil)))
    (setf (dirty g) nil)))

(defmethod game:act ((g browser-game) id frame)
  (declare (ignore id))
  (when (equal "act" (lisp-graphics/wire/frame:frame-type frame))
    (bordeaux-threads:with-lock-held ((scene-lock g))
      (when (playing g)
        (key-change g (lisp-graphics/wire/scene:act-name frame) (lisp-graphics/wire/scene:act-down frame))))))

(defvar *shipped-client* nil "A folder that holds the compiled client, in a program that came without its source.")
(defun ensure-client ()
  "Build the scene browser client if missing or stale. This sets the client
build root to output/scene-client/ under the LGE system directory."
  (setf lisp-graphics/build/client:*root* (or *shipped-client* (asdf:system-relative-pathname :lisp-graphics "output/scene-client/")))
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
