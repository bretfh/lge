(asdf:load-system :lisp-graphics/network)
(in-package #:lisp-graphics/network)

(defun active-samples-p (host)
  (let ((mixer (lisp-graphics/app-sdl::driver-mixer (lisp-graphics/app/runtime:driver host))))
    (loop for voice in (lisp-graphics/sdl/audio::mixer-active mixer)
          for samples = (lisp-graphics/sdl/audio::voice-samples voice)
          thereis (loop for i below (* 2 (lisp-graphics/sdl/audio::voice-cursor voice))
                        thereis (plusp (abs (c:mem-aref samples :float i)))))))

(defun check-picture (host)
  (multiple-value-bind (pixels w h) (lisp-graphics/app-sdl:read-pixels host)
    (assert (loop for i below (length pixels) by 4
                  thereis (> (abs (- (aref pixels i) (aref pixels 0))) 20)))
    (when (uiop:getenvp "LGE_CAPTURE")
      (c:with-pointer-to-vector-data (ptr pixels)
        (let ((surface (lisp-graphics/sdl:checked
                        (c:foreign-funcall "SDL_CreateSurfaceFrom" :int w :int h :uint #x16762004
                                           :pointer ptr :int (* w 4) :pointer))))
          (unwind-protect
               (progn
                 (assert (c:foreign-funcall "SDL_FlipSurface" :pointer surface :int 2 :bool))
                 (assert (c:foreign-funcall "SDL_SavePNG" :pointer surface
                                            :string (uiop:getenv "LGE_CAPTURE") :bool)))
            (c:foreign-funcall "SDL_DestroySurface" :pointer surface :void)))))))

(defun check-client ()
  "Inject a recorded sequence through SDL and verify the presented pixels."
  (let ((keys (when (uiop:getenvp "LGE_TEST_KEY")
                (uiop:split-string (uiop:getenv "LGE_TEST_KEY") :separator ",")))
        (next 0) (frames 0) (start (get-internal-real-time)) (heard nil))
    (lambda (scene host)
      (let ((now (/ (- (get-internal-real-time) start) internal-time-units-per-second)))
        (unless heard (setf heard (active-samples-p host)))
        (when (> now 60) (error "Timed out waiting for live scene"))
        (when (and (ready scene) (> (incf frames) 5) (> now next))
          (cond (keys
                 (let* ((name (pop keys))
                        (usage (c:foreign-funcall "SDL_GetScancodeFromName" :string name :int))
                        (window (lisp-graphics/app-sdl::driver-window (lisp-graphics/app/runtime:driver host))))
                   (assert (plusp usage))
                   (dolist (kind '(:key :key-up))
                     (lisp-graphics/sdl:push-event window (list kind usage 0)))
                   (setf next (+ now .26))))
                ((>= frames 22)
                 (check-picture host)
                 (when (uiop:getenvp "LGE_TEST_CURSOR")
                   (assert (and (cursor scene)
                                (c:pointer-eq (cursor scene) (c:foreign-funcall "SDL_GetCursor" :pointer)))))
                 (when (uiop:getenvp "LGE_TEST_SOUND")
                   (assert heard)
                   (assert (>= (plays scene) (parse-integer (uiop:getenv "LGE_TEST_SOUND")))))
                 (format t "~&PASS live SDL connection, ~D frames and ~D plays~%" frames (plays scene))
                 (throw 'done t))))))))
(let ((args (uiop:command-line-arguments)))
  (catch 'done
    (connect (parse-integer (first args)) :title (or (uiop:getenv "LGE_TITLE") "LGE")
             :capture (when (member "--test" args :test #'equal) (check-client)))))
