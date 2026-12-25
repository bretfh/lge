(defpackage #:lisp-graphics/run/pool
  (:use #:cl)
  (:local-nicknames (#:d #:lisp-graphics/data)
                    (#:fault #:lisp-graphics/run/fault))
  (:documentation "A batch of thunks run at once, adapted from lge/src/pool.lisp.

Work is CLAIMED rather than dealt. A chunk with forty things in it and a chunk
with four are not the same amount of work, and dealing them out evenly leaves
most of the pool waiting on whoever drew the big one. Each worker takes the next
job whenever it is free, and the thread that handed the batch out takes jobs too
rather than watching.

RUN-JOBS with no pool, or with one job, is a loop on the calling thread. That is
what makes the parallel version of a phase and the serial version the same code,
and therefore what makes comparing them mean anything at all.

Workers belong to the pool and do not require an actor system.")
  (:export #:*workers* #:pool #:make-pool #:stop-pool #:pool-size #:run-jobs #:*pool*
           #:with-pool))
(in-package #:lisp-graphics/run/pool)

(defvar *workers*
  (max 2 (1- (or (ignore-errors
                   (parse-integer (uiop:run-program '("nproc")
                                                    :output '(:string :stripped t))))
                 4))))

(defvar *pool* nil)

(defstruct (pool (:constructor %pool))
  (threads '() :type list)
  (jobs #() :type simple-vector)
  (invoke #'funcall)
  (cursor 0 :type #+sbcl sb-ext:word #+miser fixnum)
  (size 0 :type fixnum)
  (start nil)
  (done nil)
  (stopping nil))

(defun %drain (pool)
  "Take jobs until there are none, and answer.

ATOMIC-INCF hands back the value from before the bump, which is this worker's
index and nobody else's. A job that throws is recorded and the batch carries on:
the caller is waiting on a count of finished workers, and one exception must not
strand it."
  (let ((jobs (pool-jobs pool)))
    (loop
      (let ((i (lisp-graphics/implementation:atomic-incf (pool-cursor pool))))
        (when (>= i (length jobs)) (return))
        (let ((job (svref jobs i)))
          (when job
            (fault:attempt (lambda () (funcall (pool-invoke pool) job)) "a job in a batch")))))))

(defun %worker (pool)
  (lambda ()
    (loop
      (lisp-graphics/implementation:wait-on-semaphore (pool-start pool))
      (when (pool-stopping pool) (return))
      (%drain pool)
      (lisp-graphics/implementation:signal-semaphore (pool-done pool)))))

(defun make-pool (&optional (workers *workers*))
  (let ((pool (%pool :size workers
                     :start (lisp-graphics/implementation:make-semaphore)
                     :done (lisp-graphics/implementation:make-semaphore))))
    (setf (pool-threads pool)
          (loop :for i :below workers
                :collect (lisp-graphics/implementation:make-thread (%worker pool) :name (format nil "graphics pool ~a" i))))
    pool))

(defun stop-pool (pool)
  (when pool
    (setf (pool-stopping pool) t)
    (lisp-graphics/implementation:signal-semaphore (pool-start pool) (pool-size pool))
    (dolist (thread (pool-threads pool))
      (handler-case (lisp-graphics/implementation:join-thread thread :timeout 2)
        (error () nil)))
    (setf (pool-threads pool) '()))
  t)

(defun run-jobs (jobs &optional (pool *pool*))
  "Run every thunk in JOBS and answer once they are all done."
  (let ((jobs (coerce jobs 'simple-vector)))
    (if (or (null pool)
            (zerop (pool-size pool))
            (<= (length jobs) 1))
        (map nil (lambda (job) (when job (fault:attempt job "a job"))) jobs)
        (progn
          (setf (pool-invoke pool) (lisp-graphics/app/runtime:capture-bindings #'funcall)
                (pool-jobs pool) jobs
                (pool-cursor pool) 0)
          (lisp-graphics/implementation:signal-semaphore (pool-start pool) (pool-size pool))
          (%drain pool)
          (dotimes (i (pool-size pool))
            (lisp-graphics/implementation:wait-on-semaphore (pool-done pool)))
          (setf (pool-jobs pool) #() (pool-invoke pool) #'funcall)))
    (length jobs)))

(defmacro with-pool ((&optional (workers '*workers*)) &body body)
  `(let ((*pool* (make-pool ,workers)))
     (unwind-protect (progn ,@body)
       (stop-pool *pool*))))
