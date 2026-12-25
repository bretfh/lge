(defpackage #:lisp-graphics/test/examples
  (:use #:cl)
  (:export #:run-example))
(in-package #:lisp-graphics/test/examples)

(defun run-example (name)
  "Evaluate a repository example in CL-USER and return its last value."
  (let ((*package* (find-package :cl-user)))
    (with-open-file (stream (asdf:system-relative-pathname
                             :lisp-graphics (format nil "test/examples/~A.lisp" name)))
      (loop with result for form = (let ((*read-eval* nil)) (read stream nil stream))
            until (eq form stream)
            do (setf result (eval form)) finally (return result)))))
