(defpackage #:lisp-graphics/studio/pipeline
  (:use #:cl #:lisp-graphics/scene)
  (:local-nicknames (#:recipes #:lisp-graphics/studio/recipes) (#:json #:com.inuoe.jzon))
  (:export #:start #:stop #:start-configured))
(in-package #:lisp-graphics/studio/pipeline)

(defvar *worker* nil)
(defvar *lock* (bordeaux-threads:make-lock "mesh provider"))

(defun shutdown ()
  (recipes:disconnect)
  (when *worker*
    (let ((worker *worker*))
      (setf *worker* nil)
      (ignore-errors (close (uiop:process-info-input worker)))
      (ignore-errors (close (uiop:process-info-output worker)))
      (ignore-errors
        (loop repeat 20 while (uiop:process-alive-p worker) do (sleep .05))
        (when (uiop:process-alive-p worker) (uiop:terminate-process worker))
        (uiop:wait-process worker)))))

(defun stop ()
  "Disconnect the registry and close the local worker. Existing baked
geometry and pose keys remain usable. Calling STOP twice is safe."
  (bordeaux-threads:with-lock-held (*lock*) (shutdown)))

(defun exchange (message timeout)
  (unless *worker* (error "The provider process is offline"))
  (let ((out (uiop:process-info-input *worker*)) (in (uiop:process-info-output *worker*)))
    (handler-case
        (sb-ext:with-timeout timeout
          (when (equal (field message "action") "describe")
            (loop for line = (read-line in nil nil)
                  until (equal line "3dpipeline/provider/1")
                  do (unless line (error "Provider stopped during startup"))))
          (write-line (json:stringify message) out)
          (finish-output out)
          (let ((line (read-line in nil nil)))
            (unless line (error "Provider exited before returning a result"))
            (json:parse line)))
      (sb-ext:timeout () (shutdown) (error "Provider timeout. Baked geometry retained."))
      (error (e) (shutdown) (error "Provider transport failed. ~A" e)))))

(defun evaluate (recipe)
  (bordeaux-threads:with-lock-held (*lock*)
    (let ((answer (exchange (object "action" "build" "recipe" recipe) 15)))
      (when (field answer "error") (error "~A" (field answer "error")))
      answer)))

(defun start (directory &rest systems)
  "Only the trusted launcher selects the pipeline checkout and additional ASDF files."
  (let ((dir (truename (uiop:ensure-directory-pathname directory))))
    (bordeaux-threads:with-lock-held (*lock*)
      (when *worker* (error "A pipeline is already connected"))
      (setf *worker*
            (uiop:launch-program
             (append (list (namestring (merge-pathnames "3dpipeline-sbcl" dir))
                           "--script" "tools/providers.lisp")
                     (mapcar (lambda (file) (namestring (truename file))) systems))
             :input :stream :output :stream :error-output *error-output* :external-format :utf-8))
      (let ((answer (exchange (object "action" "describe") 120)))
        (unless (eql (field answer "protocol") 1) (shutdown) (error "Unsupported provider protocol"))
        (recipes:connect (field answer "operations") #'evaluate)
        (format t "~&Connected ~D mesh operations~%" (length (recipes:operations)))))))

(defun start-configured ()
  "Start the worker in LGE_PIPELINE. Load any trusted ASDF files named
by the colon-separated LGE_PROVIDERS variable before discovering operations."
  (apply #'start (or (uiop:getenv "LGE_PIPELINE") (error "Set LGE_PIPELINE to a checkout"))
         (remove "" (uiop:split-string (or (uiop:getenv "LGE_PROVIDERS") "") :separator ":")
                 :test #'equal)))
