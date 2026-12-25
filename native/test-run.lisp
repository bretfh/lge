;;; Run a check with a private project. Preserve evidence only by request.
(require :asdf)
(require :sb-posix)
(let* ((keep (uiop:getenvp "LGE_TEST_ROOT"))
       (root (ensure-directories-exist (uiop:ensure-directory-pathname (or keep "output/checks/"))))
       (dir (uiop:ensure-directory-pathname
             (uiop:run-program (list "mktemp" "-d" (namestring (merge-pathnames "lge-test-XXXXXXXX" (truename root))))
                               :output '(:string :stripped t))))
       (status 1))
  (unwind-protect
       (progn
         (when keep (format t "~&Keeping test output in ~A~%" dir))
         (sb-posix:setenv "LGE_TEST_DIR" (namestring dir) 1)
         (setf status (nth-value 2 (uiop:run-program (uiop:command-line-arguments)
                                    :input :interactive :output :interactive :error-output :interactive
                                    :ignore-error-status t))))
    (unless keep (uiop:delete-directory-tree dir :validate t)))
  (uiop:quit status))
