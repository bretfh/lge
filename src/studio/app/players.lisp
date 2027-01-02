(in-package #:lisp-graphics/studio/app)

(defclass player-session ()
  ((shown :initform nil :accessor players-shown)
   (locals :initform nil :accessor player-locals)
   (share :initform nil :accessor player-share)
   (port :initform 8391 :accessor player-port)
   (lag :initform 0 :accessor player-lag)
   (clock :initform 0 :accessor player-clock)
   (pending :initform nil :accessor player-pending)
   (drop :initform nil :accessor player-drop)
   (lost :initform 0 :accessor player-lost)
   (remap :initform nil :accessor player-remap)))

(defun player-of (pane)
  (let ((viewers (app:viewers (pane-host pane))))
    (or (find (embed:screen-viewer (pane-screen pane)) viewers) (first viewers))))

(defmethod app:relative-pointer-p ((node running-view) viewer)
  (declare (ignore viewer))
  (let* ((page (running-view-page node)) (pane (find-pane page (page-shown page))))
    (and pane (pane-focused pane) (not (page-picking page)) (not (page-still page)) (not (pane-halted pane))
         (eq :running (studio:program-status (page-program page)))
         (app:relative-pointer-p (app:root (pane-host pane)) (player-of pane)))))

(defun player-action (pane events)
  (let ((viewer (player-of pane)) (session (pane-players pane)))
    (loop for event in events for code = (first event)
          for wrapped = (rt:from-viewer viewer event)
          when (cond ((eq code :blur) (setf (player-pending session) nil) t)
                     ((and (player-drop session) (member code '(:key :down :pad-down :finger-down)))
                      (setf (player-drop session) nil) (incf (player-lost session)) nil)
                     ((or (plusp (player-lag session)) (player-pending session))
                      (push (cons (+ (player-clock session) (/ (player-lag session) 1000)) wrapped)
                            (player-pending session))
                      nil)
                     (t t))
            collect wrapped)))

(defun ready-input (pane seconds)
  (let* ((session (pane-players pane)) (share (player-share session))
         (now (incf (player-clock session) seconds)) (due nil) (pending nil))
    (dolist (row (reverse (player-pending session)))
      (if (and (null pending) (<= (car row) now)) (push (cdr row) due) (push row pending)))
    (setf (player-pending session) pending)
    (nconc (nreverse due) (when share (uiop:symbol-call :lisp-graphics/app-browser :share-input share)))))

(defun end-sharing (pane)
  (let ((share (shiftf (player-share (pane-players pane)) nil)))
    (when share (uiop:symbol-call :lisp-graphics/app-browser :close-share share))))

(defun drive-players (page pane events seconds)
  (let ((ok (studio:drive-host (page-program page) (pane-host pane) :events events :seconds seconds))
        (share (player-share (pane-players pane))))
    (setf (pane-halted pane) (not ok) (pane-elapsed pane) 0)
    (when ok
      (when share (uiop:symbol-call :lisp-graphics/app-browser :present-share share))
      (update-player-screen page pane))))

(defun update-player-screen (page pane)
  (embed:update-screen (pane-screen pane))
  (let ((trace (cdr (assoc (pane-host pane) (studio::program-captures (page-program page))))))
    (when (and trace (not (window-history-note trace)))
      (multiple-value-bind (audio update) (embed:screen-cost (pane-screen pane))
        (r:note-presentation (or (window-history-live trace) (window-history-run trace)) audio update)))))

(defun tick-players (page pane seconds)
  (unless (or (page-still page) (pane-halted pane))
    (let ((events (ready-input pane seconds)))
      (when events
        (drive-players page pane events (when (embed:screen-delay (pane-screen pane)) (pane-elapsed pane)))
        (ui:invalidate (app:root (page-app page)))))))

(defun players-button (page)
  (let* ((pane (find-pane page (page-shown page))) (session (and pane (pane-players pane))))
    (when session
      (db-button "players" (title "Players ~D" (length (app:viewers (pane-host pane)))) :players :toggle
                 (if (players-shown session) :selected :quiet) 94))))

(defun change-player (page pane viewer)
  (let ((session (pane-players pane)))
    (rt:require-viewer (pane-host pane) viewer)
    (drive-players page pane (player-action pane '((:blur))) nil)
    (setf (player-remap session) nil (pane-focused pane) nil
          (embed:screen-viewer (pane-screen pane)) viewer)
    (embed:update-screen (pane-screen pane))))

(defun current-pane (page)
  (or (find-pane page (page-shown page)) (error "Choose a running window.")))

(defmethod perform ((page running-page) (verb (eql :players)) action)
  (let* ((pane (current-pane page)) (host (pane-host pane)) (session (pane-players pane)))
    (case action
      (:toggle (setf (players-shown session) (not (players-shown session))))
      (:join
       (let ((viewer (rt:new-viewer host (app:width host) (app:height host))))
         (drive-players page pane (list (rt:viewer-change viewer :join)) nil)
         (push viewer (player-locals session))
         (change-player page pane viewer)))
      (:leave
       (let ((viewer (player-of pane)))
         (unless (member viewer (player-locals session)) (error "Choose a local guest."))
         (change-player page pane (first (app:viewers host)))
         (drive-players page pane (list (rt:viewer-change viewer :leave)) nil)
         (setf (player-locals session) (remove viewer (player-locals session)))))
      (:serve
       (when (player-share session) (error "Already sharing this window."))
       (asdf:load-system :lisp-graphics/app-browser)
       (setf (player-share session)
             (uiop:symbol-call :lisp-graphics/app-browser :share-host host (player-port session))))
      (:offline
       (change-player page pane (first (app:viewers host)))
       (drive-players page pane (end-sharing pane) nil))
      (:drop (setf (player-drop session) (not (player-drop session))))
      (:cancel (setf (player-remap session) nil))
      (t (change-player page pane action)))
    (core:invalidate page)))

(defmethod perform ((page running-page) (verb (eql :connection)) change)
  (destructuring-bind (key value) change
    (let ((session (pane-players (current-pane page))) (n (round (studio-number value))))
      (ecase key
        (:port (check-type n (integer 1024 65535)) (setf (player-port session) n))
        (:lag (check-type n (integer 0 2000)) (setf (player-lag session) n))))))

(defmethod perform ((page running-page) (verb (eql :remap)) binding)
  (let ((pane (current-pane page)))
    (setf (player-remap (pane-players pane)) binding)
    (switch-running-mode page nil)
    (ui:focus (page-app page) "running")))

(defun capture-binding (page pane event)
  (let* ((session (pane-players pane)) (binding (player-remap session)) (viewer (player-of pane)))
    (when binding
      (let ((spec (case (first event)
                    (:key (unless (= 41 (second event)) (list :key (second event))))
                    (:pad-down (list :pad (second event)))
                    (:down (list :mouse (or (fourth event) 1))))))
        (when spec
          (destructuring-bind (target old edge action) binding
            (declare (ignore old))
            (apply #'app:bind-action (pane-host pane) action :target target :viewer viewer :edge edge :replace t spec)))
        (when (or spec (eq (first event) :key))
          (setf (player-remap session) nil)
          (core:invalidate page))
        t))))

(defun player-fields (pane)
  (let* ((host (pane-host pane)) (session (pane-players pane)) (current (player-of pane))
         (share (player-share session)) (bindings (app:action-bindings host current)))
    (append
     (list (studio-section "Players" (title "Tick ~D" (app:tick host))))
     (loop for viewer in (app:viewers host) for id = (app:viewer-id viewer)
           for local = (or (eq viewer (first (app:viewers host))) (member viewer (player-locals session)))
           collect (db-button (title "player-~D" id)
                              (title "~A ~D    ~D x ~D" (if local "Local" "Browser") id (app:width viewer) (app:height viewer))
                              :players viewer (if (eq viewer current) :selected :button)))
     (list (db-row (db-button "join" "Add player" :players :join)
                   (db-button "leave" "Remove" :players :leave :button :grow (not (member current (player-locals session)))))
           (studio-section "Browser" (if share "This computer" "Offline"))
           (if share
               (studio-copy (title "http://127.0.0.1:~D/" (player-port session)))
               (db-row (studio-text "Port" "body subtle" 76)
                       (ui:number-field (player-port session) :id "player-port" :on-change :connection :subject :port
                                        :low 1024 :high 65535 :width :grow)))
           (db-button "serve" (if share "Stop sharing" "Start local server") :players (if share :offline :serve))
           (studio-section "Studio input" (title "~D dropped" (player-lost session)))
           (db-row (studio-text "Delay" "body subtle" 76)
                   (ui:number-field (player-lag session) :id "player-delay" :on-change :connection :subject :lag
                                    :low 0 :high 2000 :unit "ms" :width :grow))
           (db-button "drop" (if (player-drop session) "Cancel drop" "Drop next press") :players :drop)
           (studio-section "Controls" (title "Player ~D" (app:viewer-id current))))
     (when (player-remap session)
       (list (studio-copy "Press a key or controller button, or click inside the game. Escape cancels.")
             (db-button "cancel-remap" "Cancel" :players :cancel)))
     (unless bindings (list (studio-copy "No actions bound for this player.")))
     (loop for binding in bindings for (target (kind code) edge action) = binding for i from 0
           for held = (app:action-held-p host action :target target :viewer current)
           collect (db-row (studio-text (title "~A~(~A~)~A" (if held "* " "") action (if (eq edge :release) " up" "")) "body" :grow)
                           (db-button (title "remap-~D" i) (if (eq kind :key) (princ-to-string code) (title "~@(~A~) ~A" kind code)) :remap binding
                                      (if held :selected :button) 130))))))

(defmethod fields :around ((page running-page))
  (let ((pane (find-pane page (page-shown page))))
    (if (and pane (players-shown (pane-players pane))) (player-fields pane) (call-next-method))))

