;; Only consume JSCL tokens in conditional branches the reader is skipping.
#+miser
(set-dispatch-macro-character #\# #\j
  (lambda (stream char arg)
    (declare (ignore char arg))
    (unless *read-suppress* (error "Live JSCL syntax requires a bridge."))
    (read stream t nil t)))
