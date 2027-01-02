(defpackage #:lisp-graphics/app
  (:use #:cl)
  (:local-nicknames (#:core #:lisp-graphics/core) (#:rt #:lisp-graphics/app/runtime))
  (:import-from #:lisp-graphics/app/context #:context #:make-context #:context-session
                #:viewer #:viewer-id #:viewer-joined #:viewer-left #:render-view
                #:make-viewer #:viewer-width #:viewer-height #:viewer-node #:viewer-output)
  (:documentation "Launch one root factory. Bind actions in CORE:ENTER and submit output in CORE:RENDER.")
  (:export #:run #:stop #:post #:drive #:root #:input-filter #:release-input #:context #:bind-action #:action-bindings #:touch-region #:action-inputs #:action-held-p #:observed-host #:monotonic-us #:sample-cost #:key-code #:key-name #:sample #:tick
           #:viewer #:viewer-id #:current-viewer #:viewers #:render-view #:viewer-joined #:viewer-left #:relative-pointer-p
           #:width #:height #:with-session #:elapsed #:dropped-time))
(in-package #:lisp-graphics/app)

(defgeneric relative-pointer-p (root viewer)
  (:documentation "Request unbounded (:relative dx dy) motion for VIEWER instead of (:move x y).
Specialize on the scene or focused widget. Release the request on :blur
and accept absolute motion on hosts that cannot capture the pointer.")
  (:method (root viewer) (declare (ignore root viewer)) nil))

(defstruct session
  root backend driver width height variables values observer clock input-filter sample-cost
  (generation 0) changes (lock (lisp-graphics/implementation:make-mutex :name "application edits")) edits
  (status :starting) (tick 0) (sample 0) (elapsed 0) (dropped 0)
  viewers (next-viewer 0) seed period (lag 0) (held (make-hash-table :test #'equal)) bindings regions (contacts (make-hash-table))
  (cache (make-hash-table :test 'equal))
  (nodes (make-hash-table)) (next-node 0)
  (output (make-hash-table)) contributions pending events)
(defvar *observed-host* nil)
(defun monotonic-us ()
  "Read the profiling clock in microseconds, independently of simulated time."
  #+sbcl
  (multiple-value-bind (seconds nanos) (sb-unix:clock-gettime sb-unix:clock-monotonic)
    (+ (* seconds 1000000) (floor nanos 1000)))
  #-sbcl (round (* 1000000 (get-internal-real-time)) internal-time-units-per-second))
(defun sample-cost (host)
  "Return elapsed microseconds, process CPU microseconds bytes allocated and tree plus viewer rendering microseconds before observation."
  (values-list (session-sample-cost (context-session host))))
(defun observed-host ()
  "Return the application host during its observation callback, or NIL outside one."
  *observed-host*)

(defvar *locals* nil)
(defvar *active* nil)
(defvar *node* nil)
(defvar *batch* nil)

(defun rt:register-local (variable initializer)
  "Initialize a dynamic registry binding once per launch, before the root factory runs."
  (setf *locals* (acons variable initializer (remove variable *locals* :key #'car))))
(defun call-in-session (state thunk)
  (if (eq state *active*) (funcall thunk)
      (let ((*active* state))
        (progv (session-variables state) (session-values state)
          (unwind-protect (funcall thunk)
            (loop for cell on (session-values state) for var in (session-variables state)
                  do (setf (car cell) (symbol-value var))))))))
(defun rt:capture-bindings (function)
  "Carry the current registry and simulation bindings into a parallel batch."
  (if (null *active*) function
      (let* ((state *active*) (names (session-variables state))
             (values (mapcar #'symbol-value names)))
        (lambda (&rest args)
          (let ((*active* state))
            (progv names values (apply function args)))))))
(defmacro with-session ((host) &body body)
  "Evaluate BODY with the resource bindings of HOST on the application thread."
  `(call-in-session (context-session ,host) (lambda () ,@body)))

(defmacro define-reader (name slot doc)
  `(defun ,name (host) ,doc (,slot (context-session host))))
(defgeneric root (host)
  (:documentation "Return the mounted application root.")
  (:method ((host context)) (session-root (context-session host))))
(defun width (target)
  "Return the host's logical width or a viewer's current window width in pixels."
  (etypecase target (context (session-width (context-session target))) (viewer (viewer-width target))))
(defun height (target)
  "Return the host's logical height or a viewer's current window height in pixels."
  (etypecase target (context (session-height (context-session target))) (viewer (viewer-height target))))
(defun current-viewer ()
  "The viewer during its input, lifecycle or RENDER-VIEW call. NIL during shared work."
  rt:*viewer*)
(defun viewers (host)
  "List current viewers in connection order. A headless or SDL launch starts with one."
  (copy-list (session-viewers (context-session host))))
(defun rt:require-viewer (host viewer)
  (unless (member viewer (session-viewers (context-session host)))
    (error "Viewer ~S does not belong to this session" viewer))
  viewer)
(defun rt:new-viewer (host width height &optional controls)
  (check-type width (integer 1 *))
  (check-type height (integer 1 *))
  (make-viewer (incf (session-next-viewer (context-session host))) width height controls))
(defun rt:private-output (viewer) (viewer-output viewer))
(define-reader tick session-tick "Number of completed simulation steps.")
(define-reader sample session-sample "Sequence number of the last presentation.")
(define-reader elapsed session-elapsed "Seconds advanced by the simulation.")
(define-reader dropped-time session-dropped "Seconds skipped by the catch-up limit.")
(define-reader rt:contributions session-contributions "Ordered, retained (node-id . output) pairs.")
(define-reader rt:events session-events "Transient events from the last presentation.")
(defun rt:viewer-events (host viewer)
  (loop for event in (rt:events host) for id = (rt:audience event)
        when (or (null id) (eql id (viewer-id viewer))) collect event))
(define-reader rt:backend session-backend "Destination selected by the launcher.")
(define-reader rt:driver session-driver "Adapter-owned state.")
(defun (setf rt:driver) (value host) (setf (session-driver (context-session host)) value))
(defun rt:running-p (host)
  (and (context-session host) (eq :running (session-status (context-session host)))))
(defun rt:now (host)
  "Read the host clock in seconds. Simulation time advances only in DRIVE."
  (let ((clock (session-clock (context-session host))))
    (if clock (funcall clock) (/ (get-internal-real-time) internal-time-units-per-second))))
(defun rt:resize (host width height)
  (let ((state (context-session host)))
    (when (eq :sdl (session-backend state))
      (let ((local (first (session-viewers state))))
        (setf (viewer-width local) width (viewer-height local) height)))
    (setf (session-width state) width (session-height state) height)
    (core:invalidate (root host))))
(defun rt:local (host key factory)
  (let ((cache (session-cache (context-session host))))
    (or (gethash key cache) (setf (gethash key cache) (funcall factory)))))
(defun rt:node-key (host)
  (unless (and *node* (eq host (core:context *node*)))
    (error "A presentation needs its owning node and host"))
  (let* ((s (context-session host)) (ids (session-nodes s)))
    (if rt:*viewer*
        (or (viewer-node rt:*viewer*) (setf (viewer-node rt:*viewer*) (incf (session-next-node s))))
        (or (gethash *node* ids) (setf (gethash *node* ids) (incf (session-next-node s)))))))
(defun rt:submit (host name item)
  "Collect a named contribution. A successful render replaces the entire previous batch."
  (unless (and *node* (eq (core:context *node*) host))
    (error "Submit ~S during CORE:RENDER or APP:RENDER-VIEW on its owning host" name))
  (when (assoc name *batch* :test #'equal) (error "Duplicate draw name ~S" name))
  (push (cons name item) *batch*)
  item)
(defun rt:resource-changed (kind name)
  "Number declarations in submission order. Retain the delta only when recording."
  (when (and *active* (session-observer *active*))
    (push (list (incf (session-generation *active*)) kind name) (session-changes *active*))))
(defun rt:emit (host event)
  (push event (session-pending (context-session host)))
  event)
(defmethod core:render :around ((node core:node) (host context))
  (if (context-session host)
      (let ((*batch* nil) (*node* node))
        (multiple-value-prog1 (call-next-method)
          (setf (gethash node (session-output (context-session host)))
                (mapcar (lambda (item) (cons (rt:node-key host) (cdr item))) (nreverse *batch*)))))
      (call-next-method)))
(defmethod core:leave :around ((node core:node) (host context))
  (unwind-protect (call-next-method)
    (let ((s (context-session host)))
      (when s
        (remhash node (session-output s))
        (remhash node (session-nodes s))
        (setf (session-bindings s) (delete node (session-bindings s) :key #'first))))))
(defun collect-output (node table)
  (append (loop for child in (core:children node) append (collect-output child table))
          (gethash node table)))

(defun join-viewer (host viewer)
  (let* ((state (context-session host)) (rt:*viewer* viewer))
    (setf (session-viewers state) (append (session-viewers state) (list viewer)))
    (viewer-joined (root host) host viewer)))

(defun render-viewers (host state)
  (dolist (viewer (session-viewers state))
    (let ((rt:*viewer* viewer) (*node* (root host)) (*batch* nil))
      (render-view *node* host viewer)
      (when (and *batch* (null (viewer-node viewer)))
        (setf (viewer-node viewer) (incf (session-next-node state))))
      (setf (viewer-output viewer)
            (loop for (name . item) in (nreverse *batch*) collect (cons (viewer-node viewer) item))))))

(defun input-filter (host)
  "The function that can consume an input event before bindings and dispatch, or NIL. Set it on the application thread."
  (session-input-filter (context-session host)))
(defun (setf input-filter) (filter host)
  (check-type filter (or null function))
  (setf (session-input-filter (context-session host)) filter))

(declaim (ftype function dispatch-button send-button device-event))
(defun dispatch-input (host event)
  (when (rt::input-p event)
    (let ((rt:*viewer* (rt::input-viewer event)) (rt:*frame* (rt::input-frame event))
          (value (rt::input-event event))
          (state (context-session host)))
      (return-from dispatch-input
        (if (rt::input-lifecycle-p event)
            (ecase value
              (:join (join-viewer host rt:*viewer*))
              (:leave
               (unwind-protect
                    (progn (dispatch-input host '(:blur))
                           (viewer-left (root host) host rt:*viewer*))
                 (remhash rt:*viewer* (session-held state))
                 (setf (session-bindings state) (delete rt:*viewer* (session-bindings state) :key #'fifth))
                 (setf (session-viewers state) (delete rt:*viewer* (session-viewers state))
                       (viewer-output rt:*viewer*) nil))))
            (progn
              (rt:require-viewer host rt:*viewer*)
              (when (and (consp value) (eq (car value) :resize))
                (destructuring-bind (kind width height) value
                  (declare (ignore kind))
                  (check-type width (integer 1 *))
                  (check-type height (integer 1 *))
                  (setf (viewer-width rt:*viewer*) width (viewer-height rt:*viewer*) height)))
              (dispatch-input host value))))))
  (let* ((s (context-session host)) (keys (session-held s)) (kind (and (consp event) (car event))))
    (when (and (session-input-filter s) (member kind '(:down :move :relative :up :wheel :key :key-up :pad-down :pad-up :pad-lost :finger-down :finger-up :finger-move :touch-down :touch-up :text :composition))
               (funcall (session-input-filter s) event))
      (return-from dispatch-input t))
    (case kind
      ((:pad-down :pad-up :pad-lost :finger-down :finger-up :finger-move)
       (device-event host event))
      ((:key :key-up :down :up :touch-down :touch-up)
       (dispatch-button host event))
      (:blur
       (dolist (key (gethash rt:*viewer* keys)) (send-button s key nil))
       (remhash rt:*viewer* keys)
       (remhash rt:*viewer* (session-contacts s))
       (core:dispatch (root host) event))
      (otherwise (core:dispatch (root host) event)))))

(defun release-input (host)
  "Release held keys and cancel interactions in HOST for the current viewer."
  (dispatch-input host '(:blur)))

(defmethod rt:make-host (root width height)
  (declare (ignore root width height)) (make-context))
(declaim (ftype function drive))
(defmethod rt:start ((backend (eql :headless)) host options)
  (declare (ignore options)) (drive host))
(defmethod rt:present ((backend (eql :headless)) host) (declare (ignore host)))
(defmethod rt:close-host ((backend (eql :headless)) host) (declare (ignore host)))

(defun post (host function)
  "Queue a zero-argument FUNCTION for the next turn on the application thread.
Use this from the REPL to change declarations while a live host owns the session.
Headless applications process edits on their next DRIVE."
  (check-type function function)
  (let ((s (context-session host)))
    (lisp-graphics/implementation:with-mutex ((session-lock s))
      (unless (rt:running-p host) (error "Application is stopped"))
      (push function (session-edits s))))
  host)

(defun rt:pending-p (host)
  (let ((s (context-session host)))
    (lisp-graphics/implementation:with-mutex ((session-lock s)) (not (null (session-edits s))))))

(defun apply-edits (state)
  (let ((edits (lisp-graphics/implementation:with-mutex ((session-lock state))
                 (nreverse (shiftf (session-edits state) nil)))))
    (dolist (function edits)
      (handler-case (funcall function)
        (error (condition) (warn "Application edit failed. ~A" condition))))
    (when edits (core:invalidate (session-root state)))))

(defun drive (host &key events seconds viewer)
  "Dispatch EVENTS, advance by SECONDS if supplied and present once. Return the sample number.
Supply :VIEWER for input to a particular headless viewer. The first is the default.
With :RATE at launch, accumulate fractional steps and run at most eight steps per turn."
  (unless (rt:running-p host) (error "Application is stopped"))
  (when seconds (check-type seconds (real 0 *)))
  (with-session (host)
    (let* ((state (context-session host)) (scene (root host)) (period (session-period state))
           (observe (session-observer state))
           (start (when observe (monotonic-us))) (draw 0) (prior core:*observer*)
           (core:*observer*
             (if observe
                 (lambda (node phase work)
                   (let ((before (and (eq node scene) (eq phase :draw) (monotonic-us))))
                     (multiple-value-prog1 (if prior (funcall prior node phase work) (funcall work))
                       (when before (incf draw (- (monotonic-us) before))))))
                 prior)) (cpu (when observe (get-internal-run-time)))
           (memory (when observe (lisp-graphics/implementation:get-bytes-consed))))
      (apply-edits state)
      (let ((source (if viewer (rt:require-viewer host viewer) (first (session-viewers state)))))
        (dolist (event events)
          (dispatch-input host (if (rt::input-p event) event (rt:from-viewer source event)))))
      (flet ((advance (dt)
               (core:drive scene :seconds dt)
               (incf (session-tick state)) (incf (session-elapsed state) dt)))
        (cond ((null seconds) (core:drive scene))
              ((null period) (advance seconds))
              (t
               (incf (session-lag state) seconds)
               (multiple-value-bind (steps rest) (floor (session-lag state) period)
                 (setf (session-lag state) rest)
                 (incf (session-dropped state) (* period (max 0 (- steps 8))))
                 (if (zerop steps) (core:drive scene)
                     (loop repeat (min 8 steps) do (advance period)))))))
      (setf (session-contributions state) (collect-output scene (session-output state)))
      (let ((before (and observe (monotonic-us))))
        (render-viewers host state)
        (when before (incf draw (- (monotonic-us) before))))
      (setf (session-events state) (nreverse (shiftf (session-pending state) nil)))
      (when observe
        (flet ((us (n) (round (* n 1000000) internal-time-units-per-second)))
          (setf (session-sample-cost state)
                (list (- (monotonic-us) start) (us (- (get-internal-run-time) cpu))
                      (- (lisp-graphics/implementation:get-bytes-consed) memory) draw)))
        (let ((number (1+ (session-sample state))) (*observed-host* host))
          (funcall (session-observer state)
                   (list :sample number :tick (tick host) :elapsed (elapsed host) :seconds seconds
                         :seed (session-seed state) :dropped-time (dropped-time host)
                         :viewers (loop for v in (session-viewers state)
                                        collect (list (viewer-id v) (width v) (height v) (viewer-output v)))
                         :input-lifecycle (loop for e in events
                                                collect (when (and (rt::input-p e) (rt::input-lifecycle-p e))
                                                          (let ((v (rt::input-viewer e)))
                                                            (list (rt::input-event e) (width v) (height v)))))
                         :input-viewers (loop for e in events
                                              for v = (if (rt::input-p e) (rt::input-viewer e)
                                                          (or viewer (first (session-viewers state))))
                                              collect (and v (viewer-id v)))
                         :input (loop for e in events collect (if (rt::input-p e) (rt::input-event e) e))
                         :resources (nreverse (shiftf (session-changes state) nil))
                         :output (rt:contributions host)
                         :events (loop for cue in (rt:events host) for i from 0
                                       collect (list number i cue))))))
      (rt:present (rt:backend host) host)
      (incf (session-sample state)))))

(defun stop (host)
  "Release the root and its host exactly once. Call from the owner of the session."
  (when (rt:running-p host)
    (rt:quiesce (rt:backend host) host)
    (with-session (host)
      (let ((s (context-session host)))
        (lisp-graphics/implementation:with-mutex ((session-lock s))
          (setf (session-status s) :stopped (session-edits s) nil)))
      (unwind-protect
           (dolist (viewer (viewers host))
             (dispatch-input host (rt:viewer-change viewer :leave)))
        (unwind-protect (core:unmount (root host))
          (rt:close-host (rt:backend host) host)))))
  nil)

(defun run (factory &rest options &key (backend :headless) (width 1280) (height 800)
                                   rate title port seed frames capture observe clock viewports vsync)
  "Call zero-argument FACTORY once. :HEADLESS returns a manually driven host.
:SDL runs on the calling thread until close. :BROWSER serves locally until STOP.
Supply :RATE in steps per second to request fixed-step simulation.
:VIEWPORTS lists (width height) pairs for multi-viewer headless tests.
:CLOCK is an optional zero-argument function returning monotonic seconds for live hosts.
:OBSERVE receives one read-only plist before presentation, including the initial frame.
Its :INPUT and :SECONDS can drive another single-viewer session with the same :SEED.
:SEED initializes a private random state. :FRAMES and :CAPTURE bound an SDL test run.
:VSYNC draws once for each refresh of the display. Without it frames come as fast as they are made."
  (declare (ignore title port capture vsync))
  (when (and rt:*embed* (eq backend :sdl))
    (return-from run (funcall rt:*embed* factory options)))
  (when (and viewports (not (eq backend :headless)))
    (error "Only a headless host accepts simulated viewports"))
  (when seed (check-type seed (integer 0 *)))
  (when frames (check-type frames (integer 1 *)))
  (check-type width (integer 1 *)) (check-type height (integer 1 *))
  (when rate (check-type rate (real (0) *)))
  (ecase backend
    (:headless)
    (:sdl (unless (compute-applicable-methods #'rt:start (list :sdl nil nil))
            (uiop:symbol-call :asdf :load-system "lisp-graphics/app-sdl")))
    (:browser (uiop:symbol-call :asdf :load-system "lisp-graphics/app-browser")))
  (let ((s (make-session :seed seed :observer observe :clock clock :backend backend :width width :height height :period (and rate (/ rate))
                         :variables (cons '*random-state* (mapcar #'car *locals*))
                         :values (cons (if seed (lisp-graphics/implementation:seeded-state seed) (make-random-state))
                                       (loop for (var . init) in *locals* collect (funcall init backend var))))))
    (let* ((root (call-in-session s factory))
           (host (rt:make-host root width height))
           (bindings (rt:initial-bindings root))
           (ok nil))
      (check-type root core:node)
      (when (or (core:context root) (core:parent root)) (error "Factory must return an unowned root"))
      (setf (session-variables s) (append (mapcar #'car bindings) (session-variables s))
            (session-values s) (append (mapcar #'cdr bindings) (session-values s))
            (context-session host) s (session-root s) root (session-status s) :running)
      (unwind-protect
           (progn
             (with-session (host)
               (core:mount root host)
               (unless (eq backend :browser)
                 (loop for (w h) in (or viewports (list (list width height)))
                       do (join-viewer host (rt:new-viewer host w h))))
               (rt:start backend host options))
             (rt:activate backend host)
             (setf ok t)
             host)
        (unless ok (stop host))))))
