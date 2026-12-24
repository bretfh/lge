(asdf:load-system :orrery)
(in-package #:orrery)

(defun menu-page (index)
  (let ((*rate* (if (logbitp 0 index) 1.0 0.0))
        (*sounding* (logbitp 1 index)))
    (declare-menu)
    (lisp-graphics/build/export:bundle-menu
     index '(("run" "run") ("sound" "sound") ("more" "more") ("fewer" "fewer"))
     *canvas-wide* *canvas-high*)))

(defun export-scene (declarations)
  (let* ((at *hud-at*)
         (colour '(0.94 0.96 1.0 1.0))
         (text (format nil "LGE ORRERY   t=10000.0  bodies=999  chimes=88888~%~
                            Space to pause    M for sound    Right drag to orbit~%~
                            Outer ring crossings play a chime."))
         (hud (lisp-graphics/build/export:bundle-hud text at colour '("10000.0" "999" "88888"))))
    (multiple-value-bind (data count layout)
        (text:text-rows (font:named font:+built-in+) text :at at :colour colour)
      (lisp-graphics/build/export:bundle-graph
       declarations
       (list (view:draws :pass "world" :mesh "body" :instances 0
                         :layout "body-rows" :data (make-array 0 :element-type '(unsigned-byte 8)))
             (label-draws-frame)
             (view:draws :pass "hud" :mesh text:+quad-mesh+ :instances count
                         :layout layout :data data))))
    (list :width *canvas-wide* :height *canvas-high* :test :orrery
          :actions '(:left :right :closer :further :higher :lower :run :sound)
          :sounds '("chime")
          :streams '(("world" "body" :f32) ("hud" "text-quad" :u8))
          :menus (loop for i below 4 collect (menu-page i))
          :hud hud)))

(lisp-graphics/build/miser:export-game
 (make-instance 'orrery) :title "Orrery" :initial *bodies* :graph #'export-scene
 :controls "Space pause    M sound    Right drag orbit    W/S zoom    Esc quit"
 :sources '("simulation.lisp" "player.lisp"))
