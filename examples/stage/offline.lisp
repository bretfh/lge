(asdf:load-system :stage)
(load "native/stage-view.lisp")
(in-package #:stage)

(defun menu-variant (index)
  (let ((*orbit* (if (logbitp 0 index) *orbit* 0.0))
        (*swing* (if (logbitp 1 index) *swing* 0.0)))
    (declare-menu)
    (lisp-graphics/build/export:bundle-menu index '(("orbit" 1) ("swing" 2)) *canvas-wide* *canvas-high*)))

(defun wave-data (swing)
  (let ((*swing* swing))
    (declare-rig)
    (lisp-graphics/build/export:clip-data (skin:clip-named "wave"))))

(defun export-scene (declarations)
  (let ((*clock* 10000.0))
    (lisp-graphics/build/export:bundle-graph
     declarations (list (rig-frame) (draws-frame) (arm-draws-frame)
                        (label-draws-frame) (hud-draws-frame))))
  (list :width *canvas-wide* :height *canvas-high* :wide *wide* :high *high*
        :actions '(:left :right :closer :further :higher :lower)
        :streams '(("hud" "text-quad" :u8)) :palettes '(("palette:arm" 3)) :test :stage
        :orbit *orbit* :distance *distance* :eye-height *eye-height*
        :menus (loop for i below 4 collect (menu-variant i))
        :hud (let ((*clock* 10000.0))
               (lisp-graphics/build/export:bundle-hud (hud-text) *hud-at* '(0.98 0.95 0.80 1.0) '("10000.0")))
        :off (wave-data 0.0) :wave (wave-data *swing*)))

(lisp-graphics/build/miser:export-game
 (make-instance 'stage) :title "Stage" :graph #'export-scene
 :controls "Right drag to orbit    W/S zoom    Q/E height    Esc quit"
 :sources '("camera.lisp" "player.lisp"))
