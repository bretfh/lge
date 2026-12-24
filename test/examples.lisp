(defpackage #:lisp-graphics/test/examples
  (:use #:cl)
  (:export #:run-example))
(in-package #:lisp-graphics/test/examples)

(defun run-example (file name)
  "Run a named Lisp example from the repository's own manuals in CL-USER."
  (let* ((text (uiop:read-file-string (asdf:system-relative-pathname :lisp-graphics file)))
         (marker (format nil "#+name: ~A~%#+begin_src lisp~%" name))
         (start (+ (or (search marker text)
                       (error "Missing example ~A in ~A" name file))
                   (length marker)))
         (end (search "#+end_src" text :start2 start))
         (*package* (find-package :cl-user))
         (*read-eval* nil))
    (assert end () "Unterminated example ~A in ~A" name file)
    (with-input-from-string (stream text :start start :end end)
      (loop with result for form = (read stream nil :eof) until (eq form :eof)
            do (setf result (eval form)) finally (return result)))))
