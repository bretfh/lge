(defpackage #:lisp-graphics/build/jscl
  (:use #:cl)
  (:local-nicknames (#:client #:lisp-graphics/build/client))
  (:documentation "Cross-compiling the client, from inside the running image.

It lives here rather than in a build script because BOOTSTRAP is the expensive
part. A cold image has to build JSCL from nothing, which is minutes; an image
that has already done it once recompiles the client in seconds. That difference
is the whole reason the cross-compiler is a function you call from the REPL.

WITH-CONTEXT is the load-bearing part. It pushes :JSCL-TARGET onto *FEATURES*
and swaps in JSCL's readtable, which is how one file in src/wire compiles one
way for the server and another for the client.

The pre-read exists because a reader error inside COMPILE-APPLICATION comes back
with no filename attached, and finding it by bisection is an hour. It evaluates
DEFPACKAGE and IN-PACKAGE as it reads: without that, a file naming another
file's package fails to READ, because that package is only created later by the
compile this check runs before. The evaluation is idempotent and its only effect
is that the reader can resolve the prefixes.")
  (:export #:compile-client #:*dist* #:bootstrapped-p #:home))
(in-package #:lisp-graphics/build/jscl)

(defvar *loaded* nil)
(defvar *environment* nil)
(defvar *dist*
  (uiop:ensure-directory-pathname
   (merge-pathnames "lisp-graphics/jscl-dist/" (uiop:xdg-cache-home)))
  "BOOTSTRAP writes into this, so it cannot be the read-only store path.")

(defun home ()
  "Where jscl.lisp lives. JSCL_HOME overrides; otherwise the guix profile."
  (let ((env (uiop:getenv "JSCL_HOME"))
        (guix (uiop:getenv "GUIX_ENVIRONMENT")))
    (cond (env (uiop:ensure-directory-pathname env))
          (guix (merge-pathnames "share/jscl/"
                                 (uiop:ensure-directory-pathname guix)))
          (t (error "no JSCL_HOME and no GUIX_ENVIRONMENT, so jscl.lisp ~
                     cannot be found")))))

(defun bootstrapped-p ()
  (and *environment* t))

(defun sym (name)
  (intern name :jscl-xc))

(defun call (name &rest args)
  (apply (sym name) args))

(defmacro with-context (&body body)
  `(let ((*features* (list* :jscl-target *features*))
         (*readtable* (symbol-value (sym "*JSCL-XC-READTABLE*")))
         (*package* (find-package :jscl-xc)))
     ,@body))

(defun ensure-loaded ()
  (unless *loaded*
    (format t "~&; loading the jscl cross-compiler~%")
    (load (merge-pathnames "jscl.lisp" (home)))
    (setf *loaded* t)))

(defun ensure-environment ()
  "Bootstrap the cross-compiler once, and leave jscl.js where the page loads it
from.

ENSURE-DIRECTORIES-EXIST BEFORE THE COPY. static/ holds two build outputs and
both are ignored, so the directory is not in the repository and a fresh clone
or a fresh worktree does not have one. COMPILE-APPLICATION makes it, but it
makes it after this runs, so without this line the very first make client on a
new checkout fails inside the copy and reports a missing directory rather than
anything to do with the client."
  (ensure-loaded)
  (unless *environment*
    (format t "~&; bootstrapping jscl~%")
    (with-context (call "BOOTSTRAP" (namestring *dist*) "jscl" :verbose nil))
    (let ((out (merge-pathnames "static/jscl.js" (client:root))))
      (ensure-directories-exist out)
      (uiop:copy-file (merge-pathnames "jscl.js" *dist*) out))
    (let ((ffi (find-package "JSCL-XC/FFI")))
      (when (and ffi (not (find-package "JSCL/FFI")))
        (rename-package ffi "JSCL-XC/FFI" '("JSCL/FFI"))))
    (setf *environment* (symbol-value (sym "*ENVIRONMENT*")))))

(defun restore-environment ()
  (setf (symbol-value (sym "*ENVIRONMENT*")) *environment*
        (symbol-value (sym "*GLOBAL-ENVIRONMENT*")) *environment*))

(defun pre-read (files)
  (with-context
    (let ((*package* *package*))
      (dolist (f files)
        (handler-case
            (with-open-file (in f :direction :input)
              (loop :for form := (read in nil :eof)
                    :until (eq form :eof)
                    :when (and (consp form)
                               (member (first form) '(defpackage in-package)))
                      :do (eval form)))
          (error (e) (error "syntax error in ~a:~%  ~a" f e)))))))

(defun compile-client (&key force (files (client:sources)))
  "Compile a Lisp entry point and its dependencies in load order.
The default is the engine client. Other applications bind CLIENT:*ROOT*
to a separate output directory and supply their own ordered FILES."
  (when force
    (setf *loaded* nil
          *environment* nil))
  (ensure-environment)
  (restore-environment)
  (let ((out (client:output-path))
        (runtime (merge-pathnames "static/jscl.js" (client:root))))
    (unless (probe-file runtime)
      (ensure-directories-exist runtime)
      (uiop:copy-file (merge-pathnames "jscl.js" *dist*) runtime))
    (dolist (f files)
      (unless (probe-file f)
        (error "~a is in the client file list and is not on disk" f)))
    (pre-read files)
    (ensure-directories-exist out)
    (format t "~&; compiling the client into ~a~%" (namestring out))
    (with-context
      (call "COMPILE-APPLICATION"
            (mapcar #'namestring files)
            (namestring out)
            :place "./"
            :jscl-name "jscl"))
    (namestring out)))
