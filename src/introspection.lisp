(defpackage #:lisp-graphics/introspection
  (:use #:cl)
  (:documentation "What a development tool asks of the Lisp it runs in, the same on SBCL and Miser.")
  (:export #:lambda-list #:definition-places #:method-place #:stack #:keep-variables #:contain-exit #:callers #:quit #:own-program #:arguments
           #:descriptor-stream #:memory-used #:memory-limit #:collecting-seconds #:start-profile #:finish-profile))
(in-package #:lisp-graphics/introspection)

(defun lambda-list (name)
  "The parameters of a function or macro."
  #+sbcl (sb-introspect:function-lambda-list name)
  #+miser (values (miser-ext:function-lambda-list name)))

#+miser
(defun method-place (method)
  "The file a method was written in and its offset there. Miser wraps what was written in functions of its own."
  (let ((code (uiop:symbol-call :miser-internal/clos/dispatch :m-code method)))
    (loop for function in (labels ((functions (each) (if (consp each) (append (functions (rest each)) (functions (first each))) (list each)))) (functions code))
          do (multiple-value-bind (path at) (ignore-errors (miser-ext:definition-source function))
               (when (and path (not (uiop:string-prefix-p "src/clos/" path))) (return (values path at)))))))

(defun definition-places (name kinds)
  "Lists of a file, the number of a form in it or NIL, and an offset in characters or NIL. KINDS are such as :FUNCTION and :METHOD."
  #+sbcl
  (loop for kind in kinds
        append (loop for source in (ignore-errors (sb-introspect:find-definition-sources-by-name name kind))
                     for path = (sb-introspect:definition-source-pathname source)
                     when path collect (list path (or (first (sb-introspect:definition-source-form-path source)) 0)
                                             (sb-introspect:definition-source-character-offset source))))
  #+miser
  (flet ((place (function)
           (multiple-value-bind (path at) (ignore-errors (miser-ext:definition-source function)) (when path (list (list path nil at))))))
    (when (and (fboundp name) (intersection kinds '(:function :macro :generic-function :method)))
      (append (place name)
              (let ((function (fdefinition name)))
                (when (typep function 'generic-function)
                  (loop for method in (miser-mop:generic-function-methods function) append (multiple-value-bind (path at) (method-place method) (when path (list (list path nil at)))))))))))

(defun keep-variables ()
  "Have code compiled from now on keep what STACK shows of its variables."
  #+miser (proclaim '(optimize (debug 2)))
  t)

#+miser
(defun frame-parameters (frame)
  (multiple-value-bind (values known) (miser-debug:frame-arguments frame)
    (when known
      (loop for (name . more) on (miser-ext:function-lambda-list (miser-debug:frame-function frame))
            until (member name '(&key &aux &allow-other-keys))
            when (member name '(&rest &body)) return (append found (list (cons (first more) values)))
            unless (eq name '&optional)
              collect (cons (if (consp name) (first name) name) (pop values)) into found
            finally (return found)))))

(defun stack (count)
  "The COUNT innermost calls, each a function's name and an alist of its variables."
  #+sbcl
  (loop for frame = (sb-di:top-frame) then (sb-di:frame-down frame) while frame repeat count
        collect (cons (sb-di:debug-fun-name (sb-di:frame-debug-fun frame))
                      (loop with location = (sb-di:frame-code-location frame)
                            for variable across (or (ignore-errors (sb-di::debug-fun-debug-vars (sb-di:frame-debug-fun frame))) #())
                            when (eq :valid (ignore-errors (sb-di:debug-var-validity variable location)))
                              collect (cons (sb-di:debug-var-symbol variable) (sb-di:debug-var-value variable frame)))))
  #+miser
  (miser-debug:call-with-debugging-environment
   (lambda ()
     (loop for frame in (miser-debug:compute-backtrace 0 count)
           collect (cons (miser-debug:frame-name frame)
                         (or (loop for local in (ignore-errors (miser-debug:frame-locals frame)) collect (cons (getf local :name) (getf local :value)))
                             (ignore-errors (frame-parameters frame))))))))

(defun quit (&optional (code 0))
  "End the process now, without unwinding."
  (#+sbcl sb-ext:exit #+miser miser-sys:exit :code code :abort t))

(defvar *instead* nil)
#+miser (defvar *exit* nil)
(defun contained-exit (next &rest arguments)
  (when *instead* (funcall *instead*))
  (apply next arguments))
(defun contain-exit (instead)
  "Call INSTEAD first when anything asks this process to exit. It may leave with a throw."
  (setf *instead* instead)
  #+sbcl
  (unless (sb-int:encapsulated-p 'sb-ext:exit 'program)
    (sb-int:encapsulate 'sb-ext:exit 'program #'contained-exit))
  #+miser
  (unless *exit*
    (setf *exit* #'miser-sys:exit)
    (miser-ext:without-package-locks
      (setf (fdefinition 'miser-sys:exit) (lambda (&rest arguments) (apply #'contained-exit *exit* arguments))))))

(defun callers (name)
  "Known compiled callers of a function. Inlining can hide some. Miser does not record them."
  #+sbcl
  (append (loop for (name) in (ignore-errors (sb-introspect:who-calls name)) when (symbolp name) collect name)
          (loop for function in (ignore-errors (sb-introspect:find-function-callers (symbol-function name)))
                for name = (sb-kernel:%fun-name function) when (symbolp name) collect name))
  #+miser (progn name nil))

(defun arguments ()
  "What the person who started this program wrote after its name."
  #+sbcl (rest sb-ext:*posix-argv*)
  #+miser (miser-sys:program-arguments))
(defun own-program ()
  "The path of the running program."
  (uiop:native-namestring #+sbcl sb-ext:*runtime-pathname* #+miser (miser-sys:executable-pathname)))

(defun descriptor-stream (number direction)
  "A UTF-8 stream over an open file descriptor."
  (#+sbcl sb-sys:make-fd-stream #+miser miser-sys:make-fd-stream number
   (ecase direction (:input :input) (:output :output)) t :external-format :utf-8
   :buffering #+sbcl (ecase direction (:input :line) (:output :full)) #+miser :full))

(defun memory-used () "Bytes of the heap in use." #+sbcl (sb-kernel:dynamic-usage) #+miser (miser-ext:dynamic-usage))
(defun memory-limit () "Bytes the heap can grow to, or NIL when the Lisp sets no limit." #+sbcl (sb-ext:dynamic-space-size) #+miser nil)
(defun collecting-seconds () "Time spent collecting garbage, or NIL when it is not counted." #+sbcl (/ sb-ext:*gc-run-time* internal-time-units-per-second) #+miser nil)

#+miser (defvar *recording* nil)
(defun start-profile ()
  "Sample every thread until FINISH-PROFILE."
  #+sbcl (progn (require :sb-sprof)
                (uiop:symbol-call :sb-sprof :reset)
                (uiop:symbol-call :sb-sprof :start-profiling :mode :cpu :threads :all :sample-interval 1/200))
  #+miser (progn (require "miser-prof") (setf *recording* (uiop:symbol-call :miser-prof :start (uiop:symbol-call :miser-prof :make-recording))))
  t)
(defun finish-profile ()
  "Stop sampling and return a table of the functions that took the time."
  (with-output-to-string (out)
    #+sbcl (progn (uiop:symbol-call :sb-sprof :stop-profiling)
                  (uiop:symbol-call :sb-sprof :report :type :flat :max 40 :stream out))
    #+miser (uiop:symbol-call :miser-prof :print-report (uiop:symbol-call :miser-prof :stop (shiftf *recording* nil)) :limit 40 :stream out)))
