(defpackage #:lge2/client/slynk
  (:use #:cl #:jscl/ffi)
  (:import-from #:lge2/client/js #:say)
  (:export #:connect #:*socket* #:*channel*))
(in-package #:lge2/client/slynk)

(defvar *socket* nil)
(defvar *channel* nil)

(defun url ()
  (let* ((host (clstring (oget #j:window:location "host")))
         (protocol (clstring (oget #j:window:location "protocol")))
         (scheme (if (string= protocol "https:") "wss:" "ws:")))
    (concatenate 'string scheme "//" host "/slynk")))

(defun downcased (text)
  "TEXT with symbol names lowercased and string literals left alone.

JSCL's printer ignores *PRINT-CASE*, so what PRIN1-TO-STRING gives back is
uppercase and SLY reads it as a different symbol. Doing it by hand is the only
way, and tracking the quote is what keeps a string's contents intact."
  (with-output-to-string (out)
    (let ((in-string nil))
      (dotimes (i (length text))
        (let ((c (char text i)))
          (cond ((char= c #\")
                 (write-char c out)
                 (setf in-string (not in-string)))
                (in-string (write-char c out))
                (t (write-char (char-downcase c) out))))))))

(defun send (message)
  (when (and *socket* (= (oget *socket* "readyState") 1))
    (let ((wire (downcased (let ((*print-readably* nil))
                             (prin1-to-string message)))))
      (handler-case ((oget *socket* "send") (jsstring wire))
        (error (e) (say (concatenate 'string "slynk send: " (princ-to-string e))))))))

(defun to-channel (payload)
  (when *channel*
    (send `(:channel-send ,*channel* ,payload))))

(defun prompt ()
  (to-channel `(:prompt ,(package-name *package*) ,(package-name *package*) 0 0)))

(defun connection-info ()
  "What SLY asks for first.

The module list is a claim rather than a fact: saying every common contrib is
already loaded is what stops SLY calling REQUIRE-MODULE for each one and asking
whether to disable it."
  (list :pid 0
        :style :spawn
        :encoding '(:coding-systems ("utf-8-unix"))
        :lisp-implementation '(:type "JSCL" :name "jscl" :version "1.0" :program nil)
        :machine (list :instance "browser" :type "JavaScript" :version "unknown")
        :features nil
        :modules '("slynk/mrepl" "slynk/package-fu" "slynk/fancy-inspector"
                   "slynk/arglists" "slynk/stickers" "slynk/trace-dialog")
        :package (list :name (package-name *package*)
                       :prompt (package-name *package*))
        :version "1.0.43"))

(defun create-mrepl (remote)
  "REMOTE is the channel id emacs allocated. Answers (channel thread).

The prompt is deferred through a zero timeout so the :RETURN for this call goes
out before it; sent inline, SLY sees a prompt for a REPL it has not been told
exists yet."
  (setf *channel* remote)
  (#j:window:setTimeout (lambda () (prompt)) 0)
  (list remote "jscl-thread"))

(defun interactive-eval (text)
  (let* ((form (read-from-string text))
         (result (handler-case (eval form)
                   (error (c) (return-from interactive-eval (format nil "~a" c))))))
    (let ((*print-readably* nil) (*print-case* :downcase))
      (prin1-to-string result))))

(defun eval-and-grab-output (text)
  (let (result)
    (let ((output (with-output-to-string (*standard-output*)
                    (setf result (handler-case (eval (read-from-string text))
                                   (error (c) c))))))
      (list output
            (let ((*print-readably* nil) (*print-case* :downcase))
              (prin1-to-string result))))))

(defun set-package (name)
  (let ((package (find-package (string-upcase name))))
    (when package
      (setf *package* package)
      (list (package-name package) (package-name package)))))

(defun channel-eval (text)
  "The MREPL path: evaluate, report whatever was printed, then prompt again."
  (let (result condition)
    (let ((output (with-output-to-string (*standard-output*)
                    (setf result
                          (handler-case
                              (let ((*print-readably* nil) (*print-case* :downcase))
                                (prin1-to-string (eval (read-from-string text))))
                            (error (c) (setf condition c) nil))))))
      (when (and output (string/= output ""))
        (to-channel `(:write-string ,output)))
      (if condition
          (to-channel `(:evaluation-aborted ,(princ-to-string condition)))
          (to-channel `(:write-values ((,result 0 "")))))
      (prompt))))

(defun dispatch (form)
  "One :EMACS-REX form, by the name of its operator.

By name, and never by evaluating the form. Evaluating it would need FSET to
bind functions into a package made at run time, which JSCL does not do
reliably. The three startup calls answer NIL so SLY carries on, and so does
anything unrecognised: an unknown operator returning NIL reads to SLY as an
empty result, where evaluating it would abort the connection on an undefined
function. That is why there is no completion, no arglist, no M-. and no
inspector -- they all fall through here."
  (when (and (consp form) (symbolp (car form)))
    (let ((name (symbol-name (car form)))
          (args (cdr form)))
      (cond ((string= name "CONNECTION-INFO") (connection-info))
            ((string= name "CREATE-MREPL") (create-mrepl (car args)))
            ((string= name "INTERACTIVE-EVAL") (interactive-eval (car args)))
            ((string= name "INTERACTIVE-EVAL-REGION") (interactive-eval (car args)))
            ((string= name "EVAL-AND-GRAB-OUTPUT") (eval-and-grab-output (car args)))
            ((string= name "SET-PACKAGE") (set-package (car args)))
            ((string= name "PING") (car args))
            ((string= name "SLYNK-ADD-LOAD-PATHS") nil)
            ((string= name "REQUIRE-MODULE") nil)
            ((string= name "SWANK-REQUIRE") nil)
            (t nil)))))

(defun handle-rex (args)
  (destructuring-bind (form package thread id) args
    (declare (ignore thread))
    (let* ((*package* (if package
                          (or (find-package (string-upcase (string package))) *package*)
                          *package*))
           result condition)
      (let ((output (with-output-to-string (*standard-output*)
                      (setf result
                            (handler-case (dispatch form)
                              (error (c)
                                (setf condition
                                      (handler-case (princ-to-string c)
                                        (error () "an error that will not print")))
                                nil))))))
        (when (and output (string/= output ""))
          (send `(:write-string ,output)))
        (if condition
            (send `(:return (:abort ,condition) ,id))
            (send `(:return (:ok ,result) ,id)))))))

(defun handle-channel (payload)
  (when (consp payload)
    (let ((tag (car payload)))
      (cond ((eq tag :process) (channel-eval (cadr payload)))
            ((eq tag :set-package)
             (set-package (cadr payload))
             (prompt))
            (t nil)))))

(defun word-char-p (c)
  (or (alpha-char-p c) (digit-char-p c)
      (char= c #\-) (char= c #\_) (char= c #\*) (char= c #\?)))

(defun name-char-p (c)
  (or (alpha-char-p c) (digit-char-p c) (char= c #\-) (char= c #\_)))

(defun skip-string (text i)
  (let ((n (length text))
        (i (1+ i)))
    (loop (cond ((>= i n) (return i))
                ((char= (char text i) #\\) (incf i 2))
                ((char= (char text i) #\") (return (1+ i)))
                (t (incf i))))))

(defun ensure-readable (text)
  "Intern and export every PACKAGE:SYMBOL named in TEXT before reading it.

SLY names symbols this image has never heard of, and the reader signals rather
than interning when a qualified name is not external in its package. Scanning
first turns that into a symbol nobody has a function for, which DISPATCH then
declines by name. Generic over any package, and string literals are stepped
over so a name inside one is not taken for a reference."
  (let ((i 0)
        (n (length text)))
    (loop
      (when (>= i n) (return))
      (let ((c (char text i)))
        (cond
          ((char= c #\") (setf i (skip-string text i)))
          ((alpha-char-p c)
           (let ((start i))
             (loop (incf i)
                   (unless (and (< i n) (name-char-p (char text i))) (return)))
             (if (and (< i n) (char= (char text i) #\:))
                 (let ((package (find-package (string-upcase (subseq text start i)))))
                   (incf i)
                   (when (and (< i n) (char= (char text i) #\:)) (incf i))
                   (let ((from i))
                     (loop (unless (and (< i n) (word-char-p (char text i))) (return))
                           (incf i))
                     (when (and package (> i from))
                       (export (intern (string-upcase (subseq text from i)) package)
                               package))))
                 nil)))
          (t (incf i)))))))

(defun handle (text)
  (let ((raw (clstring text)))
    (ensure-readable raw)
    (let ((message (handler-case (read-from-string raw)
                     (error (e)
                       (say (concatenate 'string "slynk read: " (princ-to-string e)))
                       nil))))
      (when message
        (let ((tag (car message)))
          (cond ((eq tag :emacs-rex) (handle-rex (cdr message)))
                ((eq tag :emacs-channel-send) (handle-channel (caddr message)))
                (t nil)))))))

(defun connect ()
  (let ((socket (new #j:WebSocket (jsstring (url)))))
    (setf *socket* socket)
    (setf (oget socket "onopen")
          (lambda (event) (declare (ignore event)) (say "slynk: relay open")))
    (setf (oget socket "onmessage")
          (lambda (event) (handle (oget event "data"))))
    (setf (oget socket "onclose")
          (lambda (event)
            (declare (ignore event))
            (say "slynk: relay closed")
            (setf *socket* nil
                  *channel* nil)))
    (setf (oget socket "onerror")
          (lambda (event) (declare (ignore event)) (say "slynk: relay error")))
    socket))

(defparameter +exports+
  '("CONNECTION-INFO" "INTERACTIVE-EVAL" "INTERACTIVE-EVAL-REGION"
    "EVAL-AND-GRAB-OUTPUT" "SET-PACKAGE" "PING" "SLYNK-ADD-LOAD-PATHS"
    "REQUIRE-MODULE" "SWANK-REQUIRE")
  "The names SLY will send qualified with SLYNK:. They have to be external in a
package that exists before the first message arrives, or the reader signals on
the qualified name and the connection never gets started.")

(defun bootstrap ()
  "Make the SLYNK and SLYNK-MREPL packages with plain function calls.

Not DEFPACKAGE. That macro expands to an EVAL-WHEN :COMPILE-TOPLEVEL which the
cross-compiler's package registry does not carry into the browser, so these
packages have to be built here, at load time, where the browser is."
  (or (find-package "SLYNK") (make-package "SLYNK" :use '("CL")))
  (export (mapcar (lambda (name) (intern name "SLYNK")) +exports+)
          (find-package "SLYNK"))
  (or (find-package "SLYNK-MREPL") (make-package "SLYNK-MREPL" :use '("CL")))
  (export (list (intern "CREATE-MREPL" "SLYNK-MREPL"))
          (find-package "SLYNK-MREPL"))
  (say "slynk: packages ready")
  (connect))

(bootstrap)
