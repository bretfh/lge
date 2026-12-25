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

(defstruct (program (:constructor %program (project system label)))
  project system label frames (status :running) (console (make-instance 'console)) problem backtrace thread
  hosts titles (lock (impl:make-mutex :name "program windows")) (done (impl:make-semaphore :name "program")) (closed (impl:make-semaphore :name "window")))
(defmethod print-object ((p program) stream)
  (print-unreadable-object (p stream :type t) (format stream "~A ~A" (program-label p) (program-status p))))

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
    (loop while (rt:running-p host) do (impl:wait-on-semaphore (program-closed program)))
    host))

(defun close-view (owner host)
  (if (program-p owner)
      (impl:with-recursive-lock ((program-lock owner)) (app:stop host))
      (app:stop host))
  (when (program-p owner)
    (setf (program-hosts owner) (remove host (program-hosts owner)))
    (impl:signal-semaphore (program-closed owner)))
  nil)

(defun contain-exit ()
  #+sbcl
  (unless (sb-int:encapsulated-p 'sb-ext:exit 'program)
    (sb-int:encapsulate 'sb-ext:exit 'program
                        (lambda (function &rest args)
                          (if *program* (throw 'program-end :finished) (apply function args))))))

(defun record-problem (program e)
  (setf (program-problem program) e
        (program-backtrace program) (with-output-to-string (out)
                                      (uiop:print-backtrace :stream out :count 60 :condition e))
        (program-frames program) (frame-places (program-project program)))
  (with-program (program) (format t "~&~A~%" e)))

(defun drive-host (program host &key events seconds)
  (let ((result
          (catch 'program-end
            (impl:with-recursive-lock ((program-lock program))
              (when (rt:running-p host)
                (block drive
                  (handler-bind ((error (lambda (e) (record-problem program e) (return-from drive nil))))
                    (with-program (program) (app:drive host :events events :seconds seconds))
                    t)))))))
    (when (eq result :finished) (close-program program :finished))
    (eq result t)))

(defun close-program (program status)
  (when (eq :running (program-status program))
    (setf (program-status program) status)
    (dolist (host (program-hosts program)) (close-view program host))
    #+sbcl (ignore-errors
            (sb-thread:interrupt-thread (program-thread program) (lambda () (when *stoppable* (throw 'program-end status))))))
  program)

(defun call-as-program (project system label function)
  (contain-exit)
  (let ((program (%program project system label)))
    (setf (program-thread program)
          (impl:make-thread
           (lambda ()
             (let ((status :failed))
               (unwind-protect
                    (setf status
                          (catch 'program-end
                            (handler-bind
                                ((error (lambda (e)
                                          (record-problem program e)
                                          (throw 'program-end :failed))))
                              (let ((*stoppable* t)) (with-program (program) (funcall function)))
                              :finished)))
                 (dolist (host (program-hosts program)) (ignore-errors (close-view program host)))
                 (setf (program-status program) (if (eq :running (program-status program)) status (program-status program)))
                 (impl:signal-semaphore (program-done program)))))
           :name (format nil "~A ~A" label system)))
    program))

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

(defun run (project &key system function)
  (let* ((target (system project system)) (entry (or function (system-entry-point target))))
    (unless entry (error "~A has no :entry-point. Choose a function to run." (system-name target)))
    (call-as-program project (system-name target) "Run"
                     (lambda ()
                       (load-project project :system (system-name target))
                       (funcall (if (functionp entry) entry (uiop:ensure-function entry :package :cl-user)))))))

(defun test (project &key system)
  (let ((name (system-name (system project system))))
    (call-as-program project name "Test"
                     (lambda ()
                       (load-definition project)
                       (asdf:test-system name)))))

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

(defun frame-places (project)
  #+sbcl
  (ignore-errors
   (remove-duplicates
    (loop for frame in (sb-debug:list-backtrace :count 80)
          for name = (and (consp frame) (frame-name (first frame)))
          append (and name (name-places project name)))
    :test #'equal :from-end t)))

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
  (let ((places (remove-duplicates (append (program-frames program)
                                           (output-places (program-project program) (program-output program)))
                                   :test #'equal :from-end t)))
    (or (remove nil places :key #'cdr) (last places))))

(defun expire-fasls (project)
  (loop with now = (get-universal-time)
        for (path . text) in (project-texts project) for key = (namestring path)
        for (date . old) = (gethash key *loaded*) for fasl = (uiop:compile-file-pathname* path)
        do (when (and old (not (equal text old)) (<= (file-write-date path) date) (uiop:file-exists-p fasl))
             #+sbcl (sb-posix:utime (namestring fasl) 0 0))
           (setf (gethash key *loaded*) (cons now text))))
