(in-package #:lisp-graphics/studio/native)

(defun copy-scene-pixels (pixels width height rgba)
  ;; SDL returns top-down BGRA. Video exports expect bottom-up RGBA.
  (let ((stride (* 4 width)))
    (dotimes (row height)
      (loop for src from (* row stride) by 4
            for dst from (* (- height row 1) stride) by 4
            repeat width do
              (setf (aref rgba dst) (cffi:mem-aref pixels :uint8 (+ src 2))
                    (aref rgba (+ dst 1)) (cffi:mem-aref pixels :uint8 (+ src 1))
                    (aref rgba (+ dst 2)) (cffi:mem-aref pixels :uint8 src)
                    (aref rgba (+ dst 3)) (cffi:mem-aref pixels :uint8 (+ src 3)))))))

(defun capture-scene (seconds width height rgba &optional (app *editor*))
  "Read the current scene into bottom-up RGBA without displaying the editor.
The caller advances the simulation to SECONDS before requesting the frame."
  (check-type seconds (real 0 *))
  (check-type width (integer 1 *))
  (check-type height (integer 1 *))
  (check-type rgba (simple-array (unsigned-byte 8) (*)))
  (when (< (length rgba) (* width height 4))
    (error "RGBA buffer too small for ~Dx~D" width height))
  (let ((surface (p:make width height)))
    (unwind-protect
         (progn
           (p:rect surface 0 0 width height (a:ink app :base))
           (gpu:present (a:app-device app) width height (p:pixels surface)
                        :display nil
                        :render (lambda (d cmd)
                                  (render-viewport (a:app-value app) d cmd (list 0 0 width height)))
                        :capture (lambda (pixels w h) (copy-scene-pixels pixels w h rgba))))
      (p:dispose surface)))
  rgba)
