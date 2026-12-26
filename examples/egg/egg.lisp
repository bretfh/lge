(defpackage #:egg
  (:use #:cl)
  (:local-nicknames (#:ui #:lisp-graphics/ui) (#:app #:lisp-graphics/app)
                    (#:core #:lisp-graphics/core) (#:canvas #:lisp-graphics/canvas))
  (:export #:start))
(in-package #:egg)

(defclass main (ui:component)
  ((left :initform 180 :accessor left)
   (running :initform nil :accessor running)))

(defparameter *styles*
  (ui:stylesheet
   '(".window" :background-color "#fff3de" :color "#30304c")
   '(".time" :color "#30304c" :font-size 40 :font-weight "bold" :text-align "center")
   '(".primary" :background-color "#373961" :color "#fffaf0" :border-radius 20)
   '(".primary:hover" :background-color "#555887")))

(defun draw-egg (left)
  (let ((shell '((:move 50 5) (:curve 95 5 95 95 50 95) (:curve 5 95 5 5 50 5) (:close))))
    (canvas:path shell :fill #xfffaf0)
    (canvas:with-clip (0 (- 95 (/ left 2)) 100 100)
      (canvas:path shell :fill #xf2b84b))
    (canvas:path shell :stroke #x30304c :weight 2)))

(defun time-text (left)
  (multiple-value-bind (minutes seconds) (floor (ceiling left) 60)
    (format nil "~D:~2,'0D" minutes seconds)))

(defmethod ui:view ((self main))
  (ui:column
   (list (ui:surface (lambda () (draw-egg (left self))) :columns 100 :rows 100 :height 200)
         (ui:label (time-text (left self)) :class "time" :height 50)
         (ui:button (if (running self) "Pause" "Start")
                    :id "start" :class "primary" :on-activate :start :width 180))
   :class "window" :stylesheet *styles* :align :center :justify :center
   :gap 12 :width :grow :height :grow))

(defmethod ui:handle-action ((self main) (action (eql :start)) event)
  (declare (ignore event))
  (setf (running self) (not (running self))))

(defmethod core:next-wakeup ((self main))
  (if (running self) 1/10 (call-next-method)))

(defmethod core:advance ((self main) seconds)
  (call-next-method)
  (when (running self)
    (setf (left self) (max 0 (- (left self) seconds))
          (running self) (plusp (left self)))
    (ui:invalidate self)))

(defun start ()
  (app:run (lambda () (make-instance 'main)) :backend :sdl :title "Egg" :width 420 :height 420))
