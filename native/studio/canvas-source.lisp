(in-package #:lisp-graphics/studio/native)

(defpackage #:lisp-graphics/canvas/game (:use #:cl #:lisp-graphics/canvas) (:export #:boot #:update #:draw))
(declaim (ftype function lisp-graphics/canvas/game:boot lisp-graphics/canvas/game:update lisp-graphics/canvas/game:draw))

(defun reset-canvas (seed)
  (setf canvas:*tick* 0 canvas:*buttons* 0 canvas:*pressed* 0 canvas:*mx* 0 canvas:*my* 0 canvas:*music* -1 canvas:*notes* nil)
  (lisp-graphics/canvas/game:boot seed))
(defun advance-canvas (code)
  (let ((buttons (ash code -18)))
    (setf canvas:*pressed* (logandc2 buttons canvas:*buttons*) canvas:*buttons* buttons
          canvas:*mx* (logand 511 code) canvas:*my* (logand 511 (ash code -9)) canvas:*notes* nil)
    (incf canvas:*tick*)
    (lisp-graphics/canvas/game:update)))
(defun draw-canvas (s x y w h)
  (let ((p:*surface* s)) (p:with-stage (s x y w h 480 270) (lisp-graphics/canvas/game:draw))))

(defun canvas-bind (doc)
  (destructuring-bind (sheet stages settings effects) (canvas-values doc)
    (setf canvas:*sheet* sheet canvas:*stages* stages
          canvas:*settings* settings canvas:*effects* effects)))
(defun process-game-source (source name evaluate)
  (let ((*package* (find-package :lisp-graphics/canvas/game)) (*read-eval* nil) (n 0))
    (with-input-from-string (in source)
      (loop with stop = (gensym) for start = (file-position in) do
        (incf n)
        (handler-case
            (let ((form (read in nil stop)))
              (when (eq form stop) (return (1- n)))
              (when evaluate (eval form)))
          (error (e)
            (let ((pos (or (position-if-not (lambda (ch) (member ch '(#\Space #\Newline #\Tab #\Return)))
                                             source :start start) start)))
              (error "~A / form ~D at line ~D / ~A" name n
                     (1+ (count #\Newline source :end pos)) e))))))))
(defun compile-scripts (doc)
  ;; Only explicit trusted Run and Apply evaluate script forms.
  (loop for script across (canvas-list doc "scripts") do
    (process-game-source (field script "source") (label-of script) t)))
