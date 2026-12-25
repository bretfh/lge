(in-package #:lisp-graphics/studio/native)

(defclass running-page (design-page)
  ((program :initform nil :accessor page-program)
   (panes :initform nil :accessor page-panes)
   (shown :initform nil :accessor page-shown)
   (seen :initform nil :accessor output-seen)
   (inspected :initform nil :accessor page-inspected)))

(defclass pane ()
  ((host :initarg :host :reader pane-host)
   (screen :initarg :screen :reader pane-screen)
   (elapsed :initform 0 :accessor pane-elapsed)
   (halted :initform nil :accessor pane-halted)
   (size :initform nil :accessor pane-size)
   (focused :initform nil :accessor pane-focused)))

(defclass window-run (studio:entry-run) ())
(defmethod studio:program-label ((program window-run)) "Show")

(defmethod page-title ((page running-page)) "Running")
(defmethod page-shown-p ((page running-page)) (page-program page))
(defmethod hint ((page running-page)) "Click the window to give it the keyboard. Click elsewhere to take it back.")

(defun designer-program (designer) (page-program (page-of designer 'running-page)))
(defun running-p (designer)
  (let ((program (designer-program designer)))
    (and program (member (studio:program-status program) '(:running :paused)) t)))

(defgeneric start-kind (kind designer)
  (:method (kind designer)
    (make-instance kind :project (designer-project designer) :system (designer-system designer) :debug t))
  (:method ((kind (eql 'studio:entry-run)) designer)
    (let ((system (studio:system (designer-project designer) (designer-system designer))))
      (cond ((studio:system-entry-point system) (call-next-method))
            ((and (designer-window designer) (uiop:string-prefix-p "lge-project-" (studio:window-package (designer-window designer))))
             (start-kind 'window-run designer))
            (t (show-page designer 'lisp-page)
               (error "~A has no entry point. Enter the function that starts it, such as ~:*~A:start." (studio:system-name system))))))
  (:method ((kind (eql 'window-run)) designer)
    (let* ((window (or (designer-window designer) (error "Choose a window first"))) (package (studio:window-package window)))
      (make-instance kind :project (designer-project designer) :system (designer-system designer) :debug t
                          :function (lambda ()
                                      (let ((class (uiop:find-symbol* (string-upcase (studio:window-class window)) (string-upcase package))))
                                        (app:run (lambda () (make-instance class)) :backend :sdl :title package
                                                                                   :width 960 :height 640)))))))

(defmethod perform ((designer designer) (verb (eql :start)) kind)
  (if (trusted-p (designer-project designer)) (perform designer :run kind)
      (ask (core:context designer) "Running this project gives its code your permissions. Continue?" :run kind)))

(defmethod perform ((designer designer) (verb (eql :run)) kind)
  (trust-project (designer-project designer))
  (stop-running designer)
  (let ((program (start-kind kind designer)) (page (page-of designer 'running-page)))
    (setf (page-program page) (studio:start-program program) (output-seen page) nil (page-inspected page) nil)
    (show-page designer 'running-page)
    (note (title "~A ~A" (studio:program-label program) (designer-system designer)))))

(defmethod perform ((designer designer) (verb (eql :stop)) arg)
  (declare (ignore arg))
  (when (running-p designer) (studio:stop (designer-program designer))))
(defmethod perform ((page running-page) (verb (eql :screen)) host) (setf (page-shown page) host))
(defmethod perform ((designer designer) (verb (eql :restart)) choice)
  (destructuring-bind (restart text) (if (consp choice) choice (list choice ""))
    (studio:choose-restart (designer-program designer) restart text)
    (dolist (pane (page-panes (page-of designer 'running-page))) (setf (pane-halted pane) nil))))
(defmethod perform ((designer designer) (verb (eql :inspect)) value) (setf (page-inspected (page-of designer 'running-page)) (list value)))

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
        (when (rt:running-p host) (tick-pane page (or (find-pane page host) (adopt-host page host)) seconds)))
      (let ((seen (list (length (studio:program-output program)) (studio:program-status program))))
        (unless (equal seen (output-seen page))
          (setf (output-seen page) seen (gethash "design-console" (a::app-scrolls app)) 1000000)
          (a:invalidate app))))))

;;; The window inside Studio

(w:defwidget running-view)
(defmethod a:widget-role ((node running-view)) :application)
(defmethod a:accepts-text-p ((node running-view)) t)

(defmethod layout:paint ((node running-view) (app a:application) placed bounds)
  (declare (ignore bounds))
  (destructuring-bind (x y w h) (layout:rectangle placed)
    (let* ((page (w:widget-arg node)) (pane (find-pane page (page-shown page))))
      (p:rect (a:app-surface app) x y w h (a:ink app :base))
      (when (and pane (plusp (min w h)))
        (setf (pane-size pane) (list (floor w) (floor h) (a:app-scale app)))
        (embed:draw-screen (pane-screen pane) (a:app-surface app) x y)))))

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
    (when (and pane (eq :running (studio:program-status (page-program page))))
      (unless (member (first event) '(:move :wheel)) (setf (pane-focused pane) t))
      (drive-pane page pane (list (local-event (first event) event placed)))
      (a:invalidate (page-app page))
      t)))

(defmethod middle ((page running-page))
  (let ((panes (page-panes page)) (program (page-program page)))
    (a:column
     (list
      (when (cdr panes)
        (a:row (loop for host in (mapcar #'pane-host panes) for i from 0
                     collect (db-button (title "screen-~D" i) (or (studio:host-title program host) "Window") :screen host
                                        (if (eq host (page-shown page)) :active :tab) 130))
               :h 36))
      (if panes (running-view :id "running" :arg page :w :grow :h :grow)
          (message-pane (db-heading (string-upcase (studio:program-status program)))
                        (a:caption "Its output is in the console." :w :grow))))
     :w :grow :h :grow)))

;;; Problems

(defun restart-row (restart i)
  (let ((label (title "~A" restart)))
    (if (member (restart-name restart) '(use-value store-value))
        (list (a:caption label :w :grow :style :small)
              (a:field (title "design-restart-~D" i) "" (list :design :restart restart) :w :grow))
        (list (db-button (title "restart-~D" i) label :restart restart :item)))))

(defmethod fields ((page running-page))
  (let ((program (page-program page)))
    (when (and program (eq :paused (studio:program-status program)))
      (append
       (list (db-heading "PAUSED"))
       (lines-of (princ-to-string (studio:program-problem program)))
       (list (db-heading "RESTARTS"))
       (loop for restart in (remove-duplicates (remove 'abort (studio:program-restarts program) :key #'restart-name)
                                               :key #'restart-name :from-end t)
             for i from 0
             append (restart-row restart i))
       (loop for frame in (studio:program-frames program) for f from 0
             append (list* (db-heading "FRAME")
                           (db-button (title "frame-~D" f) (studio:frame-label frame) :place (first (studio:frame-places frame)) :item)
                           (loop for (name . value) in (studio:frame-variables frame) for v from 0
                                 collect (db-row (a:caption (string-downcase name) :w 72 :style :small)
                                                 (db-button (title "variable-~D-~D" f v)
                                                            (let ((*print-length* 6) (*print-level* 2)) (prin1-to-string value))
                                                            :inspect value :item)))))
       (when (page-inspected page) (inspection (first (page-inspected page))))))))

(defgeneric parts (value)
  (:method (value) (list (cons "value" value)))
  (:method ((value cons)) (loop for item in (if (listp (cdr (last value))) value (list (car value) (cdr value))) for i below 40
                                collect (cons (princ-to-string i) item)))
  (:method ((value vector)) (loop for item across value for i below 40 collect (cons (princ-to-string i) item)))
  (:method ((value hash-table)) (loop for key being the hash-keys of value using (hash-value item) repeat 40
                                      collect (cons (prin1-to-string key) item)))
  (:method ((value structure-object)) (slots-of value))
  (:method ((value standard-object)) (slots-of value)))
(defun slots-of (value)
  (loop for slot in (sb-mop:class-slots (class-of value)) for name = (sb-mop:slot-definition-name slot)
        when (slot-boundp value name) collect (cons (string-downcase name) (slot-value value name))))

(defun inspection (value)
  (list* (db-heading (title "~A" (type-of value)))
         (loop for (name . part) in (parts value) for i from 0
               collect (db-row (a:caption name :w 90 :style :small)
                               (db-button (title "part-~D" i) (let ((*print-length* 6) (*print-level* 2)) (prin1-to-string part))
                                          :inspect part :item)))))

(defun problem-controls (designer)
  (let ((program (designer-program designer)))
    (when (and program (or (studio:program-problem program) (eq :failed (studio:program-status program))))
      (let ((places (studio:program-places program)))
        (when places
          (list (a:row (loop for (path . line) in places for i below 5
                             collect (db-button (title "place-~D" i) (title "~A~@[:~D~]" (file-namestring path) line)
                                                :place (cons path line) :button 170))
                       :h 34 :gap 6 :w :grow)))))))

(defun console-lines (designer)
  (let ((program (designer-program designer)))
    (append
     (when program
       (let* ((text (studio:program-output program)) (at (max 0 (- (length text) 12000))))
         (append (lines-of (string-right-trim '(#\Newline) (subseq text at)))
                 (unless (eq :running (studio:program-status program))
                   (list (info (title "~A ~(~A~)" (studio:program-label program) (studio:program-status program))))))))
     (unless (equal "" (designer-answers designer)) (lines-of (designer-answers designer))))))
