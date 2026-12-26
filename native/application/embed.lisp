(defpackage #:lisp-graphics/app-sdl/embed
  (:use #:cl)
  (:local-nicknames (#:app #:lisp-graphics/app) (#:rt #:lisp-graphics/app/runtime)
                    (#:core #:lisp-graphics/core) (#:ui #:lisp-graphics/ui/runtime)
                    (#:graph #:lisp-graphics/sdl/graph) (#:sdl #:lisp-graphics/sdl)
                    (#:p #:lisp-graphics/paint) (#:audio #:lisp-graphics/sdl/audio))
  (:export #:screen #:open-screen #:close-screen #:resize-screen #:update-screen #:draw-screen
           #:screen-host #:screen-delay #:*keep-scenes*))
(in-package #:lisp-graphics/app-sdl/embed)

(defclass screen ()
  ((host :initarg :host :reader screen-host)
   (width :initform 0 :accessor screen-width)
   (height :initform 0 :accessor screen-height)
   (scale :initform 1 :accessor screen-scale)
   (mixer :initform (audio:make-mixer) :reader screen-mixer)))
(defclass interface-screen (screen) ())
(defclass graphics-screen (screen)
  ((window :initform nil :accessor screen-window)
   (gl :initform nil :accessor screen-gl)
   (device :initform nil :accessor screen-device)
   (pixels :initform nil :accessor screen-pixels)))

(defgeneric open-screen (host))
(defgeneric close-screen (screen))
(defgeneric resize-screen (screen width height scale))
(defgeneric update-screen (screen))
(defgeneric draw-screen (screen surface x y))
(defgeneric screen-delay (screen)
  (:method ((screen screen)) (core:wait-time (app:root (screen-host screen)))))

(defmethod close-screen :before ((screen screen)) (audio:dispose (screen-mixer screen)))
(defmethod update-screen :before ((screen screen)) (audio:update (screen-mixer screen) (screen-host screen)))
(defmethod resize-screen :around ((screen screen) width height scale)
  (let ((size (list (max 1 (floor width)) (max 1 (floor height)) scale)))
    (unless (equal size (list (screen-width screen) (screen-height screen) (screen-scale screen)))
      (setf (values (screen-width screen) (screen-height screen) (screen-scale screen)) (values-list size))
      (apply #'call-next-method screen size)
      t)))
(defmethod resize-screen ((screen screen) width height scale)
  (declare (ignore scale))
  (rt:resize (screen-host screen) width height)
  (app:drive (screen-host screen) :events (list (list :resize width height))))

;;; Controls

(defmethod open-screen ((host ui:application)) (make-instance 'interface-screen :host host))

(defun forget-surface (host)
  (when (ui:app-surface host) (p:dispose (shiftf (ui:app-surface host) nil))))

(defmethod close-screen ((screen interface-screen))
  (setf (ui:app-backend (screen-host screen)) (make-instance 'core:headless))
  (forget-surface (screen-host screen)))

(defmethod resize-screen :before ((screen interface-screen) width height scale)
  (let ((host (screen-host screen)))
    (forget-surface host)
    (setf (ui:app-surface host) (p:make (floor (* width scale)) (floor (* height scale)) scale)
          (ui:app-width host) width (ui:app-height host) height (ui:app-scale host) scale
          (ui:app-backend host) host)))

(defmethod update-screen ((screen interface-screen)))

(defmethod draw-screen ((screen interface-screen) surface x y)
  (let ((own (ui:app-surface (screen-host screen))) (scale (screen-scale screen)))
    (when own
      (p:image surface (p:pixels own) x y
               (floor (* scale (screen-width screen))) (floor (* scale (screen-height screen))) (/ scale)))))

;;; Graphics

(defmethod open-screen ((host app:context))
  (let ((screen (make-instance 'graphics-screen :host host))
        (window (sdl:open-window "" (app:width host) (app:height host) :gl t :hidden t)))
    (setf (screen-window screen) window
          (screen-gl screen) (sdl:checked (sdl:gl-create window))
          (screen-device screen) (graph:make-device))
    screen))

(defmethod close-screen ((screen graphics-screen))
  (unwind-protect (when (screen-gl screen) (sdl:gl-destroy (shiftf (screen-gl screen) nil)))
    (when (screen-window screen) (sdl:close-window (shiftf (screen-window screen) nil)))))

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

(defmethod update-screen ((screen graphics-screen))
  (let ((window (screen-window screen)) (width (screen-width screen)) (height (screen-height screen)))
    (unless (zerop width)
      (sdl:checked (sdl:gl-current window (screen-gl screen)))
      (unless (equal (list width height) (multiple-value-list (sdl:window-size window)))
        (sdl:resize window width height))
      (multiple-value-bind (w h) (sdl:pixel-size window)
        (app:with-session ((screen-host screen)) (graph:frame (screen-device screen) (screen-host screen) w h))
        (setf (screen-pixels screen) (list (flip (graph:read-pixels (screen-device screen) w h) w h) w h))))))

(defmethod draw-screen ((screen graphics-screen) surface x y)
  (when (screen-pixels screen)
    (destructuring-bind (bytes w h) (screen-pixels screen)
      (cffi:with-pointer-to-vector-data (pointer bytes)
        (p:image surface pointer x y w h (/ (screen-width screen) w))))))

(defvar *keep-scenes* 5 "Seconds a scene drawn with PAINT:SCENE stays open after it was last drawn.")
(defclass shown-scene ()
  ((component :initarg :component :reader shown-component) (screen :initarg :screen :reader shown-screen)
   (drawn :initform (now) :accessor shown-drawn)))
(defvar *shown* nil)
(defun now () (/ (get-internal-real-time) internal-time-units-per-second))
(defun close-shown (shown)
  (setf *shown* (remove shown *shown*))
  (let ((host (screen-host (shown-screen shown)))) (close-screen (shown-screen shown)) (app:stop host)))
(defun shown-scene (component)
  (or (find component *shown* :key #'shown-component)
      (let ((shown (make-instance 'shown-scene :component component :screen (open-screen (app:run (lambda () component) :backend :headless)))))
        (push shown *shown*) shown)))
(defmethod p:scene ((surface p:surface) component x y width height)
  (let* ((shown (shown-scene component)) (screen (shown-screen shown)) (time (now)))
    (resize-screen screen width height (p:scale surface))
    (app:drive (screen-host screen) :seconds (min 1/10 (- time (shown-drawn shown))))
    (setf (shown-drawn shown) time)
    (update-screen screen) (draw-screen screen surface x y)
    (mapc #'close-shown (remove-if (lambda (shown) (< (- time (shown-drawn shown)) *keep-scenes*)) *shown*))))
