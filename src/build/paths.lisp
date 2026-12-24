(defpackage #:lisp-graphics/build/paths
  (:use #:cl)
  (:export #:make-path-argument))
(in-package #:lisp-graphics/build/paths)

(defun make-path-argument (variable path)
  "Pass a literal path to Make by doubling each dollar sign."
  (with-output-to-string (out)
    (format out "~A:=" variable)
    (loop for c across (namestring (truename path))
          do (when (char= c #\$) (write-char c out))
             (write-char c out))))
