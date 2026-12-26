(in-package #:lisp-graphics/studio/native)

(defclass running-page (design-page)
  ((program :initform nil :accessor page-program)
   (panes :initform nil :accessor page-panes)
   (shown :initform nil :accessor page-shown)
   (picking :initform nil :accessor page-picking)
   (picked :initform nil :accessor page-picked)
   (under :initform nil :accessor page-under)))

(defclass pane ()
  ((host :initarg :host :reader pane-host)
   (screen :initarg :screen :reader pane-screen)
   (elapsed :initform 0 :accessor pane-elapsed)
   (halted :initform nil :accessor pane-halted)
   (size :initform nil :accessor pane-size)
   (focused :initform nil :accessor pane-focused)))


(defmethod page-title ((page running-page)) "Running")
(defmethod page-shown-p ((page running-page)) (page-program page))
(defmethod hint ((page running-page)) "Click the window to give it the keyboard. Click elsewhere to take it back.")

(defun designer-program (designer) (page-program (page-of designer 'running-page)))
(defun running-p (designer)
  (let ((program (designer-program designer)))
    (and program (member (studio:program-status program) '(:running :paused)) t)))

(defgeneric start-kind (kind designer)
  (:method (kind designer)
    (make-instance (run-class designer kind) :project (designer-project designer) :system (designer-system designer) :debug t))
  (:method ((kind (eql 'studio:entry-run)) designer)
    (let ((system (studio:system (designer-project designer) (designer-system designer))))
      (cond ((studio:system-entry-point system) (call-next-method))
            ((and (designer-window designer) (uiop:string-prefix-p "lge-project-" (studio:window-package (designer-window designer))))
             (start-kind 'studio:window-run designer))
            (t (show-page designer 'lisp-page)
               (error "~A has no entry point. Enter the function that starts it, such as ~:*~A:start." (studio:system-name system))))))
  (:method ((kind (eql 'studio:window-run)) designer)
    (let ((window (or (designer-window designer) (error "Choose a window first"))))
      (make-instance (run-class designer kind) :project (designer-project designer) :system (designer-system designer) :debug t
                                               :window (studio:window-class window) :package (studio:window-package window)))))
(defun run-class (designer kind) (if (designer-apart designer) (studio:process-class kind) kind))
(defun run-kind (program)
  (typecase program (studio:window-run 'studio:window-run) (studio:test-run 'studio:test-run) (t 'studio:entry-run)))

(defmethod perform ((designer designer) (verb (eql :start)) kind)
  (if (trusted-p (designer-project designer)) (perform designer :run kind)
      (ask (a:viewer-context designer) "Running this project gives its code your permissions. Continue?" :run kind)))

(defmethod perform ((designer designer) (verb (eql :run)) kind)
  (trust-project (designer-project designer))
  (stop-running designer)
  (let ((program (start-kind kind designer)) (page (page-of designer 'running-page)))
    (setf (page-program page) (studio:start-program program) (page-picked page) nil)
    (show-page designer 'running-page)
    (note (title "~A ~A" (studio:program-label program) (designer-system designer)))))

(defmethod perform ((designer designer) (verb (eql :stop)) arg)
  (declare (ignore arg))
  (when (running-p designer) (studio:stop (designer-program designer))))
(defmethod perform ((page running-page) (verb (eql :screen)) host) (setf (page-shown page) host))
(defmethod perform ((designer designer) (verb (eql :restart)) choice)
  (destructuring-bind ((program restart) text) choice
    (studio:choose-restart program restart text)
    (dolist (pane (page-panes (page-of designer 'running-page))) (setf (pane-halted pane) nil))))

;;; Panes

(defun find-pane (page host) (find host (page-panes page) :key #'pane-host))

(defun release-pane (page pane)
  (setf (page-panes page) (remove pane (page-panes page)))
  (when (eq (pane-host pane) (page-shown page))
    (setf (page-shown page) (and (page-panes page) (pane-host (first (page-panes page))))))
  (embed:close-screen (pane-screen pane)))

(defun stop-running (designer)
  (let ((page (page-of designer 'running-page)))
    (when page
      (when (page-program page) (studio:stop (page-program page)))
      (dolist (pane (page-panes page)) (release-pane page pane)))))

(defun adopt-host (page host)
  (let ((pane (make-instance 'pane :host host :screen (embed:open-screen host))))
    (setf (page-panes page) (append (page-panes page) (list pane)))
    (unless (page-shown page) (setf (page-shown page) host))
    pane))

(defun drive-pane (page pane &optional events seconds)
  (let ((ok (studio:drive-host (page-program page) (pane-host pane) :events events :seconds seconds)))
    (setf (pane-halted pane) (not ok) (pane-elapsed pane) 0)
    (when ok (embed:update-screen (pane-screen pane)))))

(defun refresh-running (designer)
  (dolist (pane (page-panes (page-of designer 'running-page)))
    (core:invalidate (app:root (pane-host pane)))
    (setf (pane-halted pane) nil)))

(defun tick-pane (page pane seconds)
  (let* ((app (page-app page)) (host (pane-host pane)) (screen (pane-screen pane)) (size (pane-size pane)) (delay (embed:screen-delay screen)))
    (incf (pane-elapsed pane) seconds)
    (when (and size (eq :running (studio:program-status (page-program page)))
               (studio:with-program ((page-program page)) (apply #'embed:resize-screen screen size)))
      (embed:update-screen screen)
      (a:invalidate app))
    (when (and (pane-focused pane) (not (equal "running" (a:app-focus app))))
      (setf (pane-focused pane) nil)
      (drive-pane page pane '((:blur))))
    (when (and size (not (pane-halted pane)) (or (rt:pending-p host) (and delay (<= delay (pane-elapsed pane)))))
      (drive-pane page pane nil (pane-elapsed pane))
      (a:invalidate app))))

(defmethod core:advance ((page running-page) seconds)
  (let ((program (page-program page)) (app (page-app page)))
    (when program
      (dolist (pane (page-panes page))
        (unless (member (pane-host pane) (studio:program-hosts program))
          (release-pane page pane)
          (a:invalidate app)))
      (dolist (host (studio:program-hosts program))
        (when (rt:running-p host) (tick-pane page (or (find-pane page host) (adopt-host page host)) seconds))))))

;;; The window inside Studio

(w:defwidget running-view)
(defmethod a:widget-role ((node running-view)) :application)
(defmethod a:accepts-text-p ((node running-view)) t)

(defmethod show:paint-content ((node running-view) app surface placed bounds)
  (declare (ignore bounds))
  (destructuring-bind (x y w h) (layout:rectangle placed)
    (let* ((page (w:widget-arg node)) (pane (find-pane page (page-shown page))))
      (p:rect (a:app-surface app) x y w h (a:ink app :base))
      (when (and pane (plusp (min w h)))
        (setf (pane-size pane) (list (floor w) (floor h) (a:app-scale app)))
        (embed:draw-screen (pane-screen pane) surface x y)))))

(defgeneric local-event (kind event placed)
  (:method (kind event placed) (declare (ignore kind placed)) event)
  (:method ((kind (eql :wheel)) event placed) (moved-event event placed))
  (:method ((kind (eql :move)) event placed) (moved-event event placed))
  (:method ((kind (eql :down)) event placed) (moved-event event placed))
  (:method ((kind (eql :up)) event placed) (moved-event event placed)))
(defun moved-event (event placed)
  (destructuring-bind (kind x y &rest more) event
    (list* kind (- x (layout:placed-x placed)) (- y (layout:placed-y placed)) more)))

(defmethod layout:deliver ((node running-view) scene placed event)
  (declare (ignore scene))
  (let* ((page (w:widget-arg node)) (pane (find-pane page (page-shown page))))
    (when (and pane (page-picking page) (member (first event) '(:down :up :move)))
      (when (eq :down (first event)) (pick-running page pane (local-event :down event placed)))
      (return-from layout:deliver t))
    (when (and pane (eq :running (studio:program-status (page-program page))))
      (unless (member (first event) '(:move :wheel)) (setf (pane-focused pane) t))
      (drive-pane page pane (list (local-event (first event) event placed)))
      (a:invalidate (page-app page))
      t)))

(defun pick-running (page pane event)
  (let* ((host (pane-host pane)) (item (when (typep host 'a:application) (a::inspect-at host (second event) (third event)))))
    (setf (page-picking page) nil
          (page-picked page) (when item (list (a:id item) (a::entry-scene item)))
          (page-under page) (when (typep host 'a:application) (studio:pick host (second event) (third event))))
    (a:invalidate (page-app page))))

(defun window-of-object (designer object)
  (find-if (lambda (window)
             (and (string-equal (studio:window-class window) (class-name (class-of object)))
                  (string-equal (studio:window-package window) (package-name (symbol-package (class-name (class-of object)))))))
           (designer-windows designer)))

(defun picked-fields (page)
  (destructuring-bind (id object) (page-picked page)
    (list (db-heading "PICKED")
          (a:caption (title "~A~@[  ~A~]" (type-of object) id) :w :grow)
          (db-button "inspect-picked" "Inspect" :inspect object)
          (db-button "open-picked" "Open in the designer" :open-picked nil :button :grow
                     (not (or (page-under page) (window-of-object (page-designer page) object)))))))

(defmethod perform ((page running-page) (verb (eql :pick)) arg) (declare (ignore arg)) (setf (page-picking page) (not (page-picking page))))
(defmethod perform ((page running-page) (verb (eql :open-picked)) arg)
  (declare (ignore arg))
  (destructuring-bind (id object) (page-picked page)
    (let ((designer (page-designer page)))
      (if (page-under page)
          (progn (studio:select (designer-project designer) (page-under page)) (follow-choice designer))
          (progn (open-window designer (window-of-object designer object))
                 (perform (show-page designer 'interface-page) :select id))))))

(defmethod middle ((page running-page))
  (let ((panes (page-panes page)) (program (page-program page)))
    (a:column
     (list
      (when panes
        (a:row (append (loop for host in (mapcar #'pane-host panes) for i from 0
                             collect (db-button (title "screen-~D" i) (or (studio:host-title program host) "Window") :screen host
                                                (if (eq host (page-shown page)) :active :tab) 130))
                       (list (a:gap) (db-button "pick" "Pick a control" :pick nil (if (page-picking page) :selected :quiet) 120)))
               :h 36))
      (if panes (running-view :id "running" :arg page :w :grow :h :grow)
          (message-pane (db-heading (string-upcase (studio:program-status program)))
                        (a:caption (if (and (typep program 'studio:process-run) (running-p (page-designer page))) "It has its own process and window. Its output is in the console." "Its output is in the console.") :w :grow))))
     :w :grow :h :grow)))

;;; Problems

(defun restart-row (program restart i)
  (let ((label (studio:restart-title restart)))
    (if (member (studio:restart-kind restart) '("USE-VALUE" "STORE-VALUE") :test #'equal)
        (list (a:caption label :w :grow :style :small)
              (a:field (title "design-restart-~D" i) "" (list :design :restart (list program restart)) :w :grow))
        (list (db-button (title "restart-~D" i) label :restart (list (list program restart) "") :item)))))

(defgeneric debugger-rows (program)
  (:method ((program studio:program))
    (when (eq :paused (studio:program-status program))
      (append
       (list (db-heading "PAUSED"))
       (lines-of (princ-to-string (studio:program-problem program)))
       (list (db-heading "RESTARTS"))
       (loop for restart in (remove-duplicates (remove "ABORT" (studio:program-restarts program) :key #'studio:restart-kind :test #'equal)
                                               :key #'studio:restart-kind :test #'equal :from-end t)
             for i from 0
             append (restart-row program restart i))
       (loop for frame in (studio:program-frames program) for f from 0
             append (list* (db-heading "FRAME")
                           (db-button (title "frame-~D" f) (studio:frame-label frame) :place (first (studio:frame-places frame)) :item)
                           (loop for (name . value) in (studio:frame-variables frame) for v from 0
                                 collect (db-row (a:caption (string-downcase name) :w 72 :style :small)
                                                 (db-button (title "variable-~D-~D" f v)
                                                            (studio:value-text value) :inspect value :item)))))))))

(defmethod fields ((page running-page))
  (append (when (page-program page) (debugger-rows (page-program page)))
          (when (page-picked page) (picked-fields page))))

(defun problem-controls (designer)
  (let ((program (designer-program designer)))
    (when (and program (or (studio:program-problem program) (eq :failed (studio:program-status program))))
      (let ((places (studio:program-places program)))
        (when places
          (list (a:row (loop for (path . line) in places for i below 5
                             collect (db-button (title "place-~D" i) (title "~A~@[:~D~]" (file-namestring path) line)
                                                :place (cons path line) :button 170))
                       :h 34 :gap 6 :w :grow)))))))

