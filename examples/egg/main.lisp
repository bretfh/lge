(in-package #:egg)

(defclass main (ui:component)
  ((timer :initarg :timer :initform (make-instance 'timer) :reader timer)))

(defparameter *styles*
  (ui:stylesheet
   '(".window" :background-color "#fff3de" :color "#30304c")
   '(".time" :font-size 40 :font-weight "bold" :text-align "center")
   '(".primary" :background-color "#373961" :color "#fffaf0" :border-radius 20)
   '(".primary:hover" :background-color "#555887")))

(defun draw-egg (fraction)
  (let ((shell '((:move 50 5) (:curve 95 5 95 95 50 95) (:curve 5 95 5 5 50 5) (:close))))
    (canvas:path shell :fill #xfffaf0)
    (canvas:with-clip (0 (- 95 (* 90 fraction)) 100 100)
      (canvas:path shell :fill #xf2b84b))
    (canvas:path shell :stroke #x30304c :weight 2)))

(defmethod ui:view ((self main))
  (ui:column
   (list (ui:surface (lambda () (draw-egg (fraction-left (timer self)))) :columns 100 :rows 100 :height 200)
         (ui:label (time-text (timer self)) :class "time" :height 50)
         (ui:button (if (running (timer self)) "Pause" "Start")
                    :id "start" :class "primary" :on-activate :start :width 180))
   :class "window" :stylesheet *styles* :align :center :justify :center
   :gap 12 :width :grow :height :grow))

(defmethod ui:handle-action ((self main) (action (eql :start)) event)
  (declare (ignore event))
  (toggle (timer self)))

(defmethod ui:shortcut ((self main) event)
  (when (and (eq :key (first event)) (equal "Space" (app:key-name (second event))))
    (toggle (timer self))
    (ui:invalidate self)
    t))

(defmethod core:next-wakeup ((self main))
  (if (running (timer self)) 1/10 (call-next-method)))

(defmethod core:advance ((self main) seconds)
  (call-next-method)
  (when (running (timer self))
    (pass (timer self) seconds)
    (ui:invalidate self)))
