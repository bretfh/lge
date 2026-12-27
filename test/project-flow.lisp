(in-package #:project-test)

(put "interval-test/interval-test.asd"
     "(asdf:defsystem \"interval-test\" :depends-on (\"lisp-graphics/ui\" \"lisp-graphics/game\")
       :entry-point \"interval-test:start\" :components ((:file \"interval-test\")))")
(put "interval-test/interval-test.lisp" "(defpackage #:interval-test
  (:use #:cl)
  (:local-nicknames (#:ui #:lisp-graphics/ui) (#:app #:lisp-graphics/app)
                    (#:core #:lisp-graphics/core) (#:game #:lisp-graphics/game))
  (:export #:start))
(in-package #:interval-test)

(defclass session (ui:component)
  ((elapsed :initform 0 :accessor played)
   (paused :initform nil :accessor paused)
   (state :initform (if (probe-file (save-file)) (game:load-game (save-file) \"interval\" 1) #(1 0)) :reader state)))

(defun save-file () (asdf:system-relative-pathname \"interval-test\" \"progress.json\"))
(defparameter *lines* '((1 \"Wait\") (2 \"Enter\")))
(defmethod core:advance ((self session) seconds)
  (unless (or (paused self) (ui:dialog-open-p self)) (incf (played self) seconds)))

(defmethod ui:view ((self session))
  (ui:column
   (list (ui:menu \"options\" \"Options\" '((\"Pause\" :pause) (\"Save\" :save)))
         (ui:check \"Subtitles\" (= 1 (aref (state self) 1)) :id \"subtitles\" :on-change :subtitles)
         (cond ((paused self) (ui:button \"Resume\" :id \"resume\" :on-activate :resume))
               ((= 2 (aref (state self) 0)) (ui:label \"Arrived\" :id \"finish\"))
               (t (ui:table :id \"lines\" :columns (list (list :line \"Reply\" :value #'second))
                            :items *lines* :key-of #'first :on-select :reply :height 140 :width :grow))))
   :width :grow :height :grow))

(defmethod ui:handle-action ((self session) verb event)
  (ecase verb
    (:subtitles (setf (aref (state self) 1) (if (ui:event-value event) 1 0)))
    (:pause (setf (paused self) t))
    (:resume (setf (paused self) nil))
    (:reply
     (let ((line (assoc (ui:event-value event) *lines*)))
       (ui:dialog self (ui:button (second line) :id \"confirm\" :on-activate :confirm :subject (first line)))))
    (:confirm
     (setf (aref (state self) 0) (ui:event-subject event))
     (ui:close-dialog self))
    (:save (game:save-game (save-file) \"interval\" 1 (state self))))
  (ui:invalidate self))
(defun start () (app:run (lambda () (make-instance 'session)) :backend :sdl))")

(let ((project (studio:open-project (merge-pathnames "interval-test/" *dir*))))
  (assert (studio:windows project))
  (dotimes (pass 2)
    (let* ((program (studio:run project)) (host (window-of program)))
      (flet ((press (id) (studio:with-program (program) (ui:click host id)))
             (played () (uiop:symbol-call :interval-test :played (app:root host)))
             (advance (dt) (assert (studio:drive-host program host :seconds dt))))
        (unwind-protect
             (progn
               (advance 1/2)
               (when (zerop pass)
                 (press "subtitles")
                 (press "options") (press "options/0")
                 (advance 3) (assert (= 1/2 (played)))
                 (press "resume") (advance 1/2) (assert (= 1 (played)))
                 (press "lines/2") (advance 2) (assert (= 1 (played)))
                 (press "confirm")
                 (press "options") (press "options/1"))
               (assert (equalp #(2 1) (uiop:symbol-call :interval-test :state (app:root host))))
               (assert (lisp-graphics/ui/runtime:target host "finish")))
          (studio:stop program) (studio:wait program))))))
(format t "~&PASS a project combines settings, a pause menu, timed play, table choices, dialogue and restored progress~%")
