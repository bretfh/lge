(in-package #:lisp-graphics/studio)

(defvar *program* nil)

(defvar *stoppable* nil)

(defclass console (gray:fundamental-character-output-stream)
  ((text :initform (make-array 256 :element-type 'character :adjustable t :fill-pointer 0) :reader console-text)
   (lock :initform (impl:make-mutex :name "program output") :reader console-lock)))

(defmethod gray:stream-write-string ((s console) string &optional (start 0) end)
  (impl:with-mutex ((console-lock s))
    (let ((text (console-text s)))
      (loop for i from start below (or end (length string)) do (vector-push-extend (char string i) text (max 256 (length text))))
      (when (> (length text) 2000000)
        (replace text text :start2 1000000)
        (decf (fill-pointer text) 1000000))))
  string)
(defmethod gray:stream-write-char ((s console) char) (gray:stream-write-string s (string char)) char)
(defmethod gray:stream-line-column ((s console))
  (impl:with-mutex ((console-lock s))
    (let* ((text (console-text s)) (eol (position #\Newline text :from-end t)))
      (- (length text) (if eol (1+ eol) 0)))))

(defclass program ()
  ((project :initarg :project :reader program-project)
   (system :initarg :system :reader program-system)
   (status :initform :running :accessor program-status)
   (console :initform (make-instance 'console) :reader program-console)
   (problem :initform nil :accessor program-problem)
   (backtrace :initform nil :accessor program-backtrace)
   (frames :initform nil :accessor program-frames)
   (thread :initform nil :accessor program-thread)
   (hosts :initform nil :accessor program-hosts)
   (titles :initform nil :accessor program-titles)
   (lock :initform (impl:make-mutex :name "program windows") :reader program-lock)
   (done :initform (impl:make-semaphore :name "program") :reader program-done)
   (debug :initarg :debug :initform nil :reader program-debug)
   (restarts :initform nil :accessor program-restarts)
   (choice :initform nil :accessor program-choice)
   (chosen :initform (impl:make-semaphore :name "restart") :reader program-chosen)
   (request :initform nil :accessor program-request)
   (waiting :initform nil :accessor program-waiting)
   (requested :initform (impl:make-semaphore :name "program window") :reader program-requested)
   (answered :initform (impl:make-semaphore :name "program answer") :accessor program-answered)))

(defclass frame ()
  ((label :initarg :label :reader frame-label)
   (places :initarg :places :reader frame-places)
   (variables :initarg :variables :reader frame-variables)))

(defclass entry-run (program) ((function :initarg :function :initform nil)))
(defclass test-run (program) ())
(defclass load-run (program) ())
(defclass evaluation (program)
  ((text :initarg :text :reader evaluation-text)
   (package :initarg :package :accessor evaluation-package)
   (object :initarg :object :initform nil :reader evaluation-object)
   (values :initform nil :accessor evaluation-values)))

(defgeneric program-label (program)
  (:method ((program entry-run)) "Run")
  (:method ((program test-run)) "Test")
  (:method ((program load-run)) "Load")
  (:method ((program evaluation)) "Evaluate"))

(defgeneric execute (program))

(defmethod print-object ((program program) stream)
  (print-unreadable-object (program stream :type t)
    (format stream "~A ~A" (program-system program) (program-status program))))

(defun program-output (program)
  (let ((s (program-console program)))
    (impl:with-mutex ((console-lock s)) (coerce (copy-seq (console-text s)) 'simple-string))))

(defmacro with-program ((program) &body body)
  `(call-in-program ,program (lambda () ,@body)))
(defun call-in-program (program thunk)
  (let* ((out (program-console program))
         (*program* program) (*package* (find-package :cl-user)) (*readtable* *readtable*)
         (*standard-output* out) (*error-output* out) (*trace-output* out)
         (*standard-input* (make-string-input-stream ""))
         (rt:*embed* (lambda (factory options) (host-window program factory options))))
    (funcall thunk)))

(defun host-title (program host) (cdr (assoc host (program-titles program))))

(defun host-window (program factory options)
  (let ((host (apply #'app:run factory :backend :headless
                     (loop for (key value) on options by #'cddr
                           unless (member key '(:backend :title :port :frames :capture)) append (list key value)))))
    (push (cons host (getf options :title "Window")) (program-titles program))
    (setf (program-hosts program) (append (program-hosts program) (list host)))
    (loop while (rt:running-p host)
          do (impl:wait-on-semaphore (program-requested program))
             (let ((request (shiftf (program-request program) nil)))
               (when request (funcall request))))
    host))

(defgeneric close-view (owner host)
  (:method (owner host) (declare (ignore owner)) (app:stop host) nil)
  (:method ((program program) host)
    (impl:with-recursive-lock ((program-lock program)) (app:stop host))
    (setf (program-hosts program) (remove host (program-hosts program)))
    (impl:signal-semaphore (program-requested program))
    nil))

(defun contain-exit ()
  #+sbcl
  (unless (sb-int:encapsulated-p 'sb-ext:exit 'program)
    (sb-int:encapsulate 'sb-ext:exit 'program
                        (lambda (function &rest args)
                          (if *program* (throw 'program-end :finished) (apply function args))))))

(defun record-problem (program condition)
  (setf (program-problem program) condition
        (program-backtrace program) (with-output-to-string (out)
                                      (uiop:print-backtrace :stream out :count 60 :condition condition))
        (program-frames program) (frames (program-project program)))
  (with-program (program) (format t "~&~A~%" condition)))

(defgeneric handle-problem (program condition)
  (:method ((program program) condition)
    (record-problem program condition)
    (when (program-debug program)
      (setf (program-restarts program) (compute-restarts condition)
            (program-status program) :paused)
      (impl:signal-semaphore (program-answered program))
      (impl:wait-on-semaphore (program-chosen program))
      (setf (program-restarts program) nil (program-problem program) nil (program-frames program) nil
            (program-status program) :running)
      (destructuring-bind (restart . text) (shiftf (program-choice program) nil)
        (let ((*query-io* (make-two-way-stream (make-string-input-stream (format nil "~A~%" text)) (program-console program))))
          (invoke-restart-interactively restart))))))

(defun choose-restart (program restart &optional (text ""))
  (unless (and (eq :paused (program-status program)) (member restart (program-restarts program)))
    (error "That restart is no longer available"))
  (setf (program-choice program) (cons restart text))
  (impl:signal-semaphore (program-chosen program))
  program)

(defun drive-window (program host events seconds)
  (block drive
    (restart-case
        (handler-bind ((error (lambda (condition)
                                (handle-problem program condition)
                                (return-from drive nil))))
          (app:drive host :events events :seconds seconds)
          t)
      (keep-running () :report "Keep the window open" nil))))

(defun drive-host (program host &key events seconds (patience 1/4))
  (setf (program-waiting program) (append (program-waiting program) events))
  (unless (or (program-request program) (not (eq :running (program-status program))) (not (rt:running-p host)))
    (let ((events (shiftf (program-waiting program) nil)) (result nil))
      (setf (program-answered program) (impl:make-semaphore :name "program answer"))
      (setf (program-request program)
            (lambda ()
              (setf result (drive-window program host events seconds))
              (impl:signal-semaphore (program-answered program))))
      (impl:signal-semaphore (program-requested program))
      (impl:wait-on-semaphore (program-answered program) :timeout patience)
      result)))

(defun close-program (program status)
  (when (member (program-status program) '(:running :paused))
    (setf (program-status program) status)
    (dolist (host (program-hosts program)) (close-view program host))
    #+sbcl (ignore-errors
            (sb-thread:interrupt-thread (program-thread program) (lambda () (when *stoppable* (throw 'program-end status))))))
  program)

(defun start-program (program)
  (contain-exit)
  (setf (program-thread program)
        (impl:make-thread (lambda () (run-to-end program))
                          :name (format nil "~A ~A" (program-label program) (program-system program))))
  program)

(defun run-to-end (program)
  (let ((status :failed))
    (unwind-protect
         (setf status
               (catch 'program-end
                 (handler-bind ((error (lambda (condition)
                                         (handle-problem program condition)
                                         (throw 'program-end :failed))))
                   (let ((*stoppable* t)) (with-program (program) (execute program)))
                   :finished)))
      (dolist (host (program-hosts program)) (ignore-errors (close-view program host)))
      (when (member (program-status program) '(:running :paused)) (setf (program-status program) status))
      (impl:signal-semaphore (program-answered program))
      (impl:signal-semaphore (program-done program)))))

(defun wait (program)
  (impl:wait-on-semaphore (program-done program))
  (impl:signal-semaphore (program-done program))
  (program-status program))

(defun stop (program) (close-program program :stopped))


(defvar *loaded* (make-hash-table :test 'equal))

(defun load-definition (project)
  (dolist (system (systems project))
    (let ((known (asdf:registered-system (system-name system))))
      (when (and known (asdf:system-source-file known)
                 (not (uiop:pathname-equal (truename (project-file project)) (asdf:system-source-file known))))
        (asdf:clear-system (system-name system)))))
  (asdf:load-asd (project-file project))
  (expire-fasls project))

(defun load-project (project &key system)
  (let ((name (system-name (system project system))))
    (load-definition project)
    (asdf:load-system name)
    name))

(defmethod initialize-instance :after ((program entry-run) &key)
  (with-slots (project system function) program
    (unless function
      (setf function (or (system-entry-point (system project system))
                         (error "~A has no :entry-point. Choose a function to run." system))))))

(defmethod execute ((program entry-run))
  (load-project (program-project program) :system (program-system program))
  (funcall (uiop:ensure-function (slot-value program 'function) :package :cl-user)))

(defmethod execute ((program load-run))
  (load-project (program-project program) :system (program-system program)))

(defmethod execute ((program test-run))
  (load-definition (program-project program))
  (asdf:test-system (program-system program)))

(defmethod execute ((program evaluation))
  (let ((*package* (or (find-package (evaluation-package program)) *package*)) (* (evaluation-object program)))
    (with-input-from-string (in (evaluation-text program))
      (loop with end = (gensym) for form = (read in nil end) until (eq form end)
            do (setf (evaluation-values program) (multiple-value-list (eval form))
                     (evaluation-package program) (package-name *package*))))))

(defclass consequence () ((name :initarg :name :reader consequence-name)))
(defclass needs-restart (consequence) ())
(defclass needs-recompile (consequence) ())

(defgeneric consequence (operator name old new)
  (:documentation "What a running program needs after the definition NAME changes from OLD to NEW.")
  (:method (operator name old new) (declare (ignore operator name old new)) nil)
  (:method ((operator (eql :defmacro)) name old new) (declare (ignore old new)) (make-instance 'needs-recompile :name name))
  (:method ((operator (eql :defclass)) name old new)
    (flet ((shape (text)
             (let* ((form (source:definition-form (source:definition text name))) (items (source:form-items form)))
               (cons (source:form-text text (third items))
                     (loop for slot in (source:form-items (fourth items))
                           collect (source:token text (or (first (source:form-items slot)) slot)))))))
      (let ((before (shape old)) (after (shape new)))
        (unless (and (equal (first before) (first after)) (subsetp (rest before) (rest after) :test #'equal))
          (make-instance 'needs-restart :name name))))))

(defgeneric settle (consequence project)
  (:method ((consequence needs-recompile) project)
    (let ((name (princ-to-string (consequence-name consequence))))
      (dolist (match (remove-duplicates (uses project name) :key (lambda (m) (cons (match-path m) (match-line m))) :test #'equal))
        (let* ((text (ed:text (buffer project (match-path match)))) (definition (selected-definition text (match-start match))))
          (when (and definition (string/= "defpackage" (source:definition-operator definition)))
            (source:compile-definition text definition)))))))

(defun install-changes (old new)
  (let ((known (loop for definition in (source:definitions old) collect (source:form-text old (source:definition-form definition)))))
    (loop for definition in (source:definitions new)
          unless (member (source:form-text new (source:definition-form definition)) known :test #'equal)
            do (handler-case (source:compile-definition new definition)
                 (error (e) (error "~A was saved. The running version is unchanged. ~A" (source:definition-name definition) e)))
            and when (source:definition old (source:definition-signature definition))
                  collect (consequence (intern (string-upcase (source:definition-operator definition)) :keyword)
                                       (source:definition-name definition) old new)
                    into found
          finally (return (remove nil found)))))

(defun run (project &key system function debug)
  (start-program (make-instance 'entry-run :debug debug :project project :system (system-name (system project system))
                                           :function function)))

(defun test (project &key system debug)
  (start-program (make-instance 'test-run :debug debug :project project :system (system-name (system project system)))))

(defun open-view (project class &key system (width 640) (height 480))
  (load-project project :system system)
  (let ((class (if (stringp class) (uiop:safe-read-from-string (string-upcase class) :package :cl-user) class)))
    (app:run (lambda () (make-instance class)) :width width :height height)))


(defun own-path (project path)
  (let ((path (and path (ignore-errors (truename path)))))
    (and path (uiop:subpathp path (truename (project-directory project))) path)))

(defun frame-name (name)
  (cond ((symbolp name) name)
        ((atom name) nil)
        ((eq (first name) 'setf) name)
        ((member :in name) (frame-name (second (member :in name))))
        ((search "METHOD" (princ-to-string (first name)))
         (let ((specializers (find-if #'consp (cddr name))))
           (if specializers (list :method (second name) specializers) (second name))))))

(defun name-places (project name)
  (if (and (consp name) (eq :method (first name)))
      (multiple-value-bind (path at) (definition-place project (rest name))
        (when path (list (cons path (source:line-at (read-text path) at)))))
      #+sbcl
      (loop for kind in '(:function :macro)
            append (loop for source in (ignore-errors (sb-introspect:find-definition-sources-by-name name kind))
                         for path = (own-path project (sb-introspect:definition-source-pathname source))
                         for text = (and path (read-text path))
                         for d = (and text (nth (or (first (sb-introspect:definition-source-form-path source)) 0)
                                                (source:read-tree text)))
                         when path collect (cons path (if d (source:line-at text (source:form-start d)) 1))))))

(defun frame-title (name)
  (let ((name (frame-name name)))
    (string-downcase (if (eq :method (and (consp name) (first name))) (format nil "~A ~{~A~^ ~}" (second name) (third name))
                         (princ-to-string name)))))

(defun variable-name (symbol)
  (if (symbol-package symbol) (symbol-name symbol) (string-right-trim "0123456789" (symbol-name symbol))))

(defun frame-variables-of (frame)
  #+sbcl
  (let ((location (sb-di:frame-code-location frame)))
    (loop for variable across (or (ignore-errors (sb-di::debug-fun-debug-vars (sb-di:frame-debug-fun frame))) #())
          when (eq :valid (ignore-errors (sb-di:debug-var-validity variable location)))
            collect (cons (variable-name (sb-di:debug-var-symbol variable))
                          (sb-di:debug-var-value variable frame)))))

(defun frames (project)
  #+sbcl
  (ignore-errors
   (loop for frame = (sb-di:top-frame) then (sb-di:frame-down frame) while frame repeat 120
         for name = (sb-di:debug-fun-name (sb-di:frame-debug-fun frame))
         for places = (let ((name (frame-name name))) (and name (name-places project name)))
         when places
           collect (make-instance 'frame :label (frame-title name)
                                         :places places :variables (frame-variables-of frame)))))

(defun output-places (project text)
  (let ((files (mapcar #'source-file-path (lisp-files project))))
    (loop for line in (uiop:split-string text :separator '(#\Newline))
          append (loop for path in files for name = (file-namestring path)
                       for at = (search name line)
                       when at
                         collect (let* ((after (+ at (length name)))
                                        (n (and (< after (length line)) (find (char line after) ":( ")
                                                (parse-integer line :start (1+ after) :junk-allowed t))))
                                   (cons path n))))))

(defun program-places (program)
  (let ((places (remove-duplicates (append (mapcan (lambda (frame) (copy-list (frame-places frame))) (program-frames program))
                                           (output-places (program-project program) (program-output program)))
                                   :test #'equal :from-end t)))
    (or (remove nil places :key #'cdr) (last places))))

(defun expire-fasls (project)
  (loop for (path . text) in (project-texts project) for key = (namestring path)
        for old = (gethash key *loaded*) for fasl = (uiop:compile-file-pathname* path)
        do (when (and old (not (equal text old)) (uiop:file-exists-p fasl) (<= (file-write-date path) (file-write-date fasl)))
             #+sbcl (sb-posix:utime (namestring fasl) 0 0))
           (setf (gethash key *loaded*) text)))
