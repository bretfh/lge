(in-package :cl-user)
;; The embedded VM invokes a Lisp function for each command. Preserve that
;; function across startup instead of exiting when the first call returns.
(defun save-embedded (name entry)
  (miser-ext:without-package-locks
    (setf (symbol-function 'miser-internal/kernel/repl:program-entry)
          (lambda (fn) (lambda () (miser-internal/kernel/system:reinitialize) fn))))
  (miser-exe:save-the-world (concatenate 'string name ".mir")
                            :toplevel entry :level 3 :exit t
                            :report (concatenate 'string name ".stripping")))
