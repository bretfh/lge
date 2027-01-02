(in-package #:lisp-graphics/window/host)

(defun capture (app path)
  "Draw APP, save the finished frame as a PNG at PATH and return PATH."
  (frame app (lambda (ptr w h) (p:png ptr w h path)))
  path)
(defun inject (app event)
  "Pointer and keyboard events enter SDL. Text uses the decoded IME interface."
  (when (and (app-recording app) (eq :resize (first event))) (push (copy-tree event) (app-log app)))
  (case (first event)
    (:resize (apply #'sdl:resize (app-window app) (rest event)) (invalidate app))
    ((:text :composition) (handle app event))
    (otherwise (sdl:push-event (app-window app) event)))
  (poll app))
(defun click (app id)
  "Send pointer motion, press and release to the center of control ID after FRAME."
  (let ((entry (target app id)))
    (unless (enabled entry) (error "Unavailable control ~S" id))
    (multiple-value-bind (x y) (center entry)
      (dolist (kind '(:move :down :up)) (inject app (list kind x y))))))
(defun replay (app events)
  "Inject recorded EVENTS in order and return a snapshot. Restore the starting model and geometry first."
  (dolist (event events) (inject app event))
  (snapshot app))
(defun record-actions (app events)
  "Replay EVENTS in APP and return what was recorded."
  (begin-recording app)
  (unwind-protect (replay app events) (stop-recording app))
  (event-log app))
