(defpackage #:snake
  (:use #:cl)
  (:local-nicknames (#:ui #:lisp-graphics/ui) (#:app #:lisp-graphics/app)
                    (#:core #:lisp-graphics/core) (#:canvas #:lisp-graphics/canvas))
  (:export #:start))
(in-package #:snake)

(defparameter *size* 20)
(defparameter *turns*
  '(("ArrowUp" 0 -1) ("ArrowDown" 0 1) ("ArrowLeft" -1 0) ("ArrowRight" 1 0)
    ("KeyW" 0 -1) ("KeyS" 0 1) ("KeyA" -1 0) ("KeyD" 1 0)))

(defclass game (ui:component)
  ((snake :accessor snake) (food :accessor food) (way :accessor way) (next :accessor next)
   (waited :initform 0 :accessor waited)
   (best :initform 0 :accessor best)
   (state :initform :ready :accessor state)))

(defun score (game) (- (length (snake game)) 3))
(defun step-time (game) (max 0.06 (- 0.15 (* 0.003 (score game)))))
(defun free-cell (game)
  (loop for cell = (list (random *size*) (random *size*))
        unless (member cell (snake game) :test #'equal) return cell))

(defun reset (game)
  (setf (snake game) (list '(10 10) '(9 10) '(8 10))
        (way game) '(1 0) (next game) '(1 0)
        (food game) (free-cell game)))
(defmethod initialize-instance :after ((game game) &key) (reset game))

(defun crawl (game)
  (let* ((way (setf (way game) (next game)))
         (head (mapcar #'+ (first (snake game)) way))
         (ate (equal head (food game)))
         (body (if ate (snake game) (butlast (snake game)))))
    (cond ((or (member head body :test #'equal) (notevery (lambda (n) (< -1 n *size*)) head))
           (canvas:tone :thump 40)
           (setf (state game) :over (best game) (max (best game) (score game))))
          (t (setf (snake game) (cons head body))
             (when ate
               (canvas:tone :glass 72)
               (setf (food game) (free-cell game)))))))

(defun draw (game)
  (canvas:box 0 0 *size* *size* #x18212f)
  (destructuring-bind (x y) (food game)
    (canvas:box (+ x 0.2) (+ y 0.2) 0.6 0.6 #xff6b6b))
  (loop for (x y) in (snake game) for color = #xc8f58a then #x7ccf6b
        do (canvas:box (+ x 0.05) (+ y 0.05) 0.9 0.9 color)))

(defparameter *styles*
  (ui:stylesheet
   '(".window" :background-color "#0f1520")
   '("label" :color "#e8eef7" :font-size 18 :font-weight "bold")
   '(".hint" :color "#8fa0b8" :font-weight "normal" :text-align "right")))

(defmethod ui:view ((game game))
  (ui:column
   (list (ui:row (list (ui:label (format nil "Score ~D    Best ~D" (score game) (best game)) :width :grow)
                       (ui:label (ecase (state game)
                                   (:ready "Press Space to start")
                                   (:playing "Space pauses")
                                   (:paused "Paused. Press Space")
                                   (:over "Game over. Press Space"))
                                 :class "hint" :width :grow))
                 :height 30)
         (ui:surface (lambda () (draw game)) :columns *size* :rows *size*))
   :class "window" :stylesheet *styles* :padding 16 :gap 10 :width :grow :height :grow))

(defmethod ui:shortcut ((game game) event)
  (destructuring-bind (kind &optional code &rest more) event
    (declare (ignore more))
    (when (eq kind :key)
      (let* ((name (app:key-name code)) (turn (rest (assoc name *turns* :test #'equal))))
        (cond (turn (unless (equal turn (mapcar #'- (way game))) (setf (next game) turn)))
              ((equal name "Space")
               (when (eq :over (state game)) (reset game))
               (setf (state game) (if (eq :playing (state game)) :paused :playing))))
        (ui:invalidate game)))))

(defmethod core:next-wakeup ((game game))
  (if (eq :playing (state game)) (max 0 (- (step-time game) (waited game))) (call-next-method)))

(defmethod core:advance ((game game) seconds)
  (call-next-method)
  (when (and (eq :playing (state game)) (<= (step-time game) (incf (waited game) seconds)))
    (setf (waited game) 0)
    (crawl game)
    (ui:invalidate game)))

(defun start ()
  (app:run (lambda () (make-instance 'game)) :backend :sdl :title "Snake" :width 480 :height 530))
