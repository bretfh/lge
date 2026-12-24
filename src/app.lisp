(defpackage #:lisp-graphics/app
  (:use #:cl)
  (:local-nicknames (#:core #:lisp-graphics/core) (#:rt #:lisp-graphics/app/runtime))
  (:documentation "Launch one root factory. Bind actions in CORE:ENTER and submit output in CORE:RENDER.")
  (:export #:run #:stop #:post #:drive #:root #:context #:bind-action #:key-code #:key-name #:sample #:tick
           #:viewer #:viewer-id #:current-viewer #:viewers #:render-view #:viewer-joined #:viewer-left
           #:width #:height #:with-session #:elapsed #:dropped-time))
(in-package #:lisp-graphics/app)
(defstruct context
  "Host passed to portable scene methods. Its lifetime is one mount."
  session)
(defstruct (viewer (:constructor make-viewer (id width height controls)))
  "A local presentation of one simulation. Its ID is stable until departure."
  (id 0 :read-only t) width height controls output node)
(setf (documentation 'viewer-id 'function)
      "Return a number unique within this session. Reconnecting creates a new viewer.")
(defgeneric viewer-joined (root host viewer)
  (:documentation "Initialize player state after the viewer joins the mounted root.")
  (:method (root host viewer) (declare (ignore root host viewer))))
(defgeneric viewer-left (root host viewer)
  (:documentation "Release player state after held keys have been released.")
  (:method (root host viewer) (declare (ignore root host viewer))))
(defgeneric render-view (root host viewer)
  (:documentation "Submit private camera, draw, pose or material values for VIEWER.
Runs after shared rendering. Keep simulation changes in input and advance methods.")
  (:method (root host viewer) (declare (ignore root host viewer))))
(defstruct session
  root backend driver width height variables values observer clock
  (generation 0) changes (lock (sb-thread:make-mutex :name "application edits")) edits
  (status :starting) (tick 0) (sample 0) (elapsed 0) (dropped 0)
  viewers (next-viewer 0) seed period (lag 0) (held (make-hash-table :test #'equal)) bindings
  (cache (make-hash-table :test 'equal))
  (nodes (make-hash-table)) (next-node 0)
  (output (make-hash-table)) contributions pending events)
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
(define-reader root session-root "Return the mounted application root.")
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
(defun rt:controls (viewer) (and viewer (viewer-controls viewer)))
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

(defparameter *keys*
  (let ((names (make-array 256 :initial-element nil)))
    (loop for c across "ABCDEFGHIJKLMNOPQRSTUVWXYZ" for i from 4 do
      (setf (aref names i) (format nil "Key~C" c)))
    (loop for c across "1234567890" for i from 30 for j from 89 do
      (setf (aref names i) (format nil "Digit~C" c) (aref names j) (format nil "Numpad~C" c)))
    (loop for (start . group) in
          '((40 "Enter" "Escape" "Backspace" "Tab" "Space" "Minus" "Equal" "BracketLeft"
                "BracketRight" "Backslash" nil "Semicolon" "Quote" "Backquote" "Comma"
                "Period" "Slash" "CapsLock")
            (73 "Insert" "Home" "PageUp" "Delete" "End" "PageDown" "ArrowRight" "ArrowLeft"
                "ArrowDown" "ArrowUp" "NumLock" "NumpadDivide" "NumpadMultiply" "NumpadSubtract"
                "NumpadAdd" "NumpadEnter")
            (99 "NumpadDecimal")
            (224 "ControlLeft" "ShiftLeft" "AltLeft" "MetaLeft"
                 "ControlRight" "ShiftRight" "AltRight" "MetaRight"))
          do (replace names group :start1 start))
    names))
(defun key-name (usage)
  "Return the physical name for a key event, e.g. KeyW for 26, or NIL for unmapped keys."
  (when (typep usage '(unsigned-byte 8)) (aref *keys* usage)))
(defun key-code (key)
  "Resolve a binding such as :W, KeyW or :UP to a USB keyboard usage. Unknown names return NIL."
  (if (typep key '(integer 0 511)) key
      (let ((name (string key)))
        (or (cdr (assoc name '((:right . 79) (:left . 80) (:down . 81) (:up . 82)
                               (:shift . 225) (:control . 224)) :test #'string-equal))
            (when (= 1 (length name))
              (let ((i (position (char-upcase (char name 0)) "ABCDEFGHIJKLMNOPQRSTUVWXYZ1234567890")))
                (when i (+ i 4))))
            (position name *keys* :test (lambda (a b) (and b (string-equal a b))))))))
(defun bind-action (host action &key key (edge :press) (target (root host)))
  "Dispatch ACTION to TARGET once on :PRESS or :RELEASE of KEY, e.g. :SPACE or :A."
  (check-type edge (member :press :release))
  (let ((code (or (key-code key) (error "Unknown physical key ~S" key))))
    (pushnew (list target code edge action) (session-bindings (context-session host)) :test #'equal))
  action)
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

(defun dispatch-input (host event)
  (when (rt::input-p event)
    (let ((rt:*viewer* (rt::input-viewer event))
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
    (case kind
      ((:key :key-up)
       (let* ((code (or (key-code (second event)) (error "Unknown key ~S" event)))
              (down (eq kind :key)) (held (member code (gethash rt:*viewer* keys)))
              (edge (if down :press :release)) (bound nil))
         (if down (pushnew code (gethash rt:*viewer* keys))
             (setf (gethash rt:*viewer* keys) (remove code (gethash rt:*viewer* keys))))
         (dolist (binding (session-bindings s))
           (destructuring-bind (target key when action) binding
             (when (= key code)
               (setf bound t)
               (when (and (eq edge when) (if down (not held) held))
                 (core:dispatch target action)))))
         (unless bound
           (core:dispatch (root host) (list* kind code (or (cddr event) '(0)))))))
      (:blur
       (dolist (key (gethash rt:*viewer* keys)) (dispatch-input host (list :key-up key 0)))
       (remhash rt:*viewer* keys)
       (core:dispatch (root host) event))
      (otherwise (core:dispatch (root host) event)))))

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
    (sb-thread:with-mutex ((session-lock s))
      (unless (rt:running-p host) (error "Application is stopped"))
      (push function (session-edits s))))
  host)

(defun rt:pending-p (host)
  (let ((s (context-session host)))
    (sb-thread:with-mutex ((session-lock s)) (not (null (session-edits s))))))

(defun apply-edits (state)
  (let ((edits (sb-thread:with-mutex ((session-lock state))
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
    (let* ((state (context-session host)) (scene (root host)) (period (session-period state)))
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
      (render-viewers host state)
      (setf (session-events state) (nreverse (shiftf (session-pending state) nil)))
      (when (session-observer state)
        (let ((number (1+ (session-sample state))))
          (funcall (session-observer state)
                   (list :sample number :tick (tick host) :elapsed (elapsed host) :seconds seconds
                         :seed (session-seed state) :dropped-time (dropped-time host)
                         :viewers (loop for v in (session-viewers state)
                                        collect (list (viewer-id v) (width v) (height v) (viewer-output v)))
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
        (sb-thread:with-mutex ((session-lock s))
          (setf (session-status s) :stopped (session-edits s) nil)))
      (unwind-protect
           (dolist (viewer (viewers host))
             (dispatch-input host (rt:viewer-change viewer :leave)))
        (unwind-protect (core:unmount (root host))
          (rt:close-host (rt:backend host) host)))))
  nil)

(defun run (factory &rest options &key (backend :headless) (width 1280) (height 800)
                                   rate title port seed frames capture observe clock viewports)
  "Call zero-argument FACTORY once. :HEADLESS returns a manually driven host.
:SDL runs on the calling thread until close. :BROWSER serves locally until STOP.
Supply :RATE in steps per second to request fixed-step simulation.
:VIEWPORTS lists (width height) pairs for multi-viewer headless tests.
:CLOCK is an optional zero-argument function returning monotonic seconds for live hosts.
:OBSERVE receives one read-only plist before presentation, including the initial frame.
Its :INPUT and :SECONDS can drive another single-viewer session with the same :SEED.
:SEED initializes a private random state. :FRAMES and :CAPTURE bound an SDL test run."
  (declare (ignore title port capture))
  (when (and viewports (not (eq backend :headless)))
    (error "Only a headless host accepts simulated viewports"))
  (when seed (check-type seed (integer 0 *)))
  (when frames (check-type frames (integer 1 *)))
  (check-type width (integer 1 *)) (check-type height (integer 1 *))
  (when rate (check-type rate (real (0) *)))
  (ecase backend
    (:headless)
    (:sdl (asdf:load-system "lisp-graphics/app-sdl"))
    (:browser (asdf:load-system "lisp-graphics/app-browser")))
  (let ((s (make-session :seed seed :observer observe :clock clock :backend backend :width width :height height :period (and rate (/ rate))
                         :variables (cons '*random-state* (mapcar #'car *locals*))
                         :values (cons (if seed (sb-ext:seed-random-state seed) (make-random-state))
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
