(in-package #:lge2/studio/native)

(defun canvas-bind (doc)
  (destructuring-bind (sheet stages settings effects) (canvas-values doc)
    (setf lge2/canvas::*sheet* sheet lge2/canvas::*stages* stages
          lge2/canvas::*settings* settings lge2/canvas::*effects* effects)))
(defun process-game-source (source name evaluate)
  (let ((*package* (find-package :lge2/canvas)) (*read-eval* nil) (n 0))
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
