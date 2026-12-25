(defpackage #:lisp-graphics/app-sdl/embed
  (:use #:cl)
  (:local-nicknames (#:app #:lisp-graphics/app) (#:rt #:lisp-graphics/app/runtime)
                    (#:core #:lisp-graphics/core) (#:ui #:lisp-graphics/ui/runtime)
                    (#:graph #:lisp-graphics/sdl/graph) (#:sdl #:lisp-graphics/sdl)
                    (#:p #:lisp-graphics/paint) (#:audio #:lisp-graphics/sdl/audio))
  (:export #:screen #:open-screen #:close-screen #:resize-screen #:update-screen #:draw-screen
           #:screen-host #:screen-delay))
(in-package #:lisp-graphics/app-sdl/embed)

(defstruct (screen (:constructor %screen (host)))
  host window context device pixels (width 0) (height 0) (scale 1) (mixer (audio:make-mixer)))

(defun interface-p (screen) (typep (screen-host screen) 'ui:application))

(defun open-screen (host)
  (let ((screen (%screen host)))
    (unless (interface-p screen)
      (let ((window (sdl:open-window "" (app:width host) (app:height host) :gl t :hidden t)))
        (setf (screen-window screen) window
              (screen-context screen) (sdl:checked (sdl:gl-create window))
              (screen-device screen) (graph:make-device))))
    screen))

(defun close-screen (screen)
  (let ((host (screen-host screen)))
    (audio:dispose (screen-mixer screen))
    (if (interface-p screen)
        (progn
          (setf (ui:app-backend host) (make-instance 'core:headless))
          (when (ui:app-surface host) (p:dispose (shiftf (ui:app-surface host) nil))))
        (unwind-protect
             (when (screen-context screen) (sdl:gl-destroy (shiftf (screen-context screen) nil)))
          (when (screen-window screen) (sdl:close-window (shiftf (screen-window screen) nil)))))))

(defun resize-screen (screen width height scale)
  (let ((width (max 1 (floor width))) (height (max 1 (floor height))) (host (screen-host screen)))
    (unless (and (= width (screen-width screen)) (= height (screen-height screen)) (= scale (screen-scale screen)))
      (setf (screen-width screen) width (screen-height screen) height (screen-scale screen) scale)
      (when (interface-p screen)
        (let ((pw (floor (* width scale))) (ph (floor (* height scale))))
          (when (ui:app-surface host) (p:dispose (shiftf (ui:app-surface host) nil)))
          (setf (ui:app-surface host) (p:make pw ph scale)
                (ui:app-width host) width (ui:app-height host) height (ui:app-scale host) scale
                (ui:app-backend host) host)))
      (rt:resize host width height)
      (app:drive host :events (list (list :resize width height)))
      t)))

(defun flip (rgba width height)
  (declare (type (simple-array (unsigned-byte 8) (*)) rgba) (type (unsigned-byte 16) width height)
           (optimize speed))
  (let ((out (make-array (* 4 width height) :element-type '(unsigned-byte 8))))
    (dotimes (y height out)
      (let ((from (* 4 width (- height y 1))) (to (* 4 width y)))
        (declare (type fixnum from to))
        (loop for i of-type fixnum from 0 below (* 4 width) by 4 do
          (setf (aref out (+ to i)) (aref rgba (+ from i 2))
                (aref out (+ to i 1)) (aref rgba (+ from i 1))
                (aref out (+ to i 2)) (aref rgba (+ from i))
                (aref out (+ to i 3)) 255))))))

(defun update-screen (screen)
  (let ((host (screen-host screen)))
    (audio:update (screen-mixer screen) host)
    (unless (or (interface-p screen) (zerop (screen-width screen)))
      (sdl:checked (sdl:gl-current (screen-window screen) (screen-context screen)))
      (multiple-value-bind (ww wh) (sdl:window-size (screen-window screen))
        (unless (and (= ww (screen-width screen)) (= wh (screen-height screen)))
          (sdl:resize (screen-window screen) (screen-width screen) (screen-height screen))))
      (multiple-value-bind (w h) (sdl:pixel-size (screen-window screen))
        (app:with-session (host) (graph:frame (screen-device screen) host w h))
        (setf (screen-pixels screen) (list (flip (graph:read-pixels (screen-device screen) w h) w h) w h))))))

(defun screen-delay (screen) (core:wait-time (app:root (screen-host screen))))

(defun draw-screen (screen surface x y)
  (if (interface-p screen)
      (let ((host (screen-host screen)) (scale (screen-scale screen)))
        (when (ui:app-surface host)
          (p:image surface (p:pixels (ui:app-surface host)) x y
                   (floor (* scale (screen-width screen))) (floor (* scale (screen-height screen))) (/ scale))))
      (when (screen-pixels screen)
        (destructuring-bind (bytes w h) (screen-pixels screen)
          (cffi:with-pointer-to-vector-data (ptr bytes)
            (p:image surface ptr x y w h (/ (screen-width screen) w)))))))
