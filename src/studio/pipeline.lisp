(defpackage #:lisp-graphics/studio/pipeline
  (:use #:cl #:lisp-graphics/scene)
  (:local-nicknames (#:provider #:lisp-graphics/provider) (#:json #:com.inuoe.jzon) (#:shape #:lisp-graphics/studio/shape))
  (:export #:pipeline #:start #:start-configured))
(in-package #:lisp-graphics/studio/pipeline)

(defclass pipeline (provider:provider)
  ((worker :initarg :worker :accessor worker)
   (lock :initform (lisp-graphics/implementation:make-mutex :name "mesh provider") :reader lock)
   (operations :initform nil :accessor operations))
  (:default-initargs :name :3dpipeline)
  (:documentation "A 3dpipeline checkout running as a local process."))

(defun shutdown (pipeline)
  (let ((worker (shiftf (worker pipeline) nil)))
    (when worker
      (ignore-errors (close (uiop:process-info-input worker)))
      (ignore-errors (close (uiop:process-info-output worker)))
      (ignore-errors
        (loop repeat 20 while (uiop:process-alive-p worker) do (sleep .05))
        (when (uiop:process-alive-p worker) (uiop:terminate-process worker))
        (uiop:wait-process worker)))))

(defun exchange (pipeline message timeout)
  (unless (worker pipeline) (error "The provider process is offline"))
  (let ((out (uiop:process-info-input (worker pipeline))) (in (uiop:process-info-output (worker pipeline))))
    (handler-case
        (lisp-graphics/implementation:with-timeout timeout
          (when (equal (field message "action") "describe")
            (loop for line = (read-line in nil nil)
                  until (equal line "3dpipeline/provider/1")
                  do (unless line (error "Provider stopped during startup"))))
          (write-line (json:stringify message) out)
          (finish-output out)
          (let ((line (read-line in nil nil)))
            (unless line (error "Provider exited before returning a result"))
            (json:parse line)))
      (lisp-graphics/implementation:timeout () (shutdown pipeline) (error "Provider timeout. Baked geometry retained."))
      (error (e) (shutdown pipeline) (error "Provider transport failed. ~A" e)))))

(defmethod provider:operations ((pipeline pipeline)) (when (worker pipeline) (operations pipeline)))
(defmethod provider:perform ((pipeline pipeline) operation recipe job)
  (declare (ignore job))
  (when (listp recipe)
    (setf recipe (shape:recipe recipe) (gethash "operation" recipe) operation
          (gethash "version" recipe) (field (or (find operation (operations pipeline) :key (lambda (each) (field each "id")) :test #'equal) (error "The provider has no ~A" operation)) "version")))
  (lisp-graphics/implementation:with-mutex ((lock pipeline))
    (let ((answer (exchange pipeline (object "action" "build" "recipe" recipe) 15)))
      (when (field answer "error") (error "~A" (field answer "error")))
      answer)))
(defmethod provider:disconnect ((pipeline pipeline))
  (lisp-graphics/implementation:with-mutex ((lock pipeline)) (shutdown pipeline)))

(defun start (directory &rest systems)
  "The provider in the 3dpipeline checkout at DIRECTORY, with the ASDF files SYSTEMS loaded into it."
  (let* ((dir (truename (uiop:ensure-directory-pathname directory)))
         (pipeline (make-instance 'pipeline
                                  :worker (uiop:launch-program
                                           (append (list (namestring (merge-pathnames "3dpipeline-sbcl" dir)) "--script" "tools/providers.lisp")
                                                   (mapcar (lambda (file) (namestring (truename file))) systems))
                                           :input :stream :output :stream :error-output *error-output* :external-format :utf-8)))
         (answer (exchange pipeline (object "action" "describe") 120)))
    (unless (eql (field answer "protocol") 1) (shutdown pipeline) (error "Unsupported provider protocol"))
    (setf (operations pipeline) (coerce (field answer "operations") 'list))
    pipeline))

(defun start-configured ()
  "The provider in the checkout LGE_PIPELINE names, with the ASDF files in the colon-separated LGE_PROVIDERS."
  (apply #'start (or (uiop:getenv "LGE_PIPELINE") (error "Set LGE_PIPELINE to a 3dpipeline checkout"))
         (remove "" (uiop:split-string (or (uiop:getenv "LGE_PROVIDERS") "") :separator ":") :test #'equal)))
(provider:register-provider :3dpipeline 'start-configured)
