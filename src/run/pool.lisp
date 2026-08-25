(defpackage #:lge2/run/pool
  (:use #:cl)
  (:local-nicknames (#:d #:lge2/data)
                    (#:fault #:lge2/run/fault)
                    (#:actors #:lge2/run/actors))
  (:documentation "A batch of thunks run at once, adapted from lge/src/pool.lisp.

Work is CLAIMED rather than dealt. A chunk with forty things in it and a chunk
with four are not the same amount of work, and dealing them out evenly leaves
most of the pool waiting on whoever drew the big one. Each worker takes the next
job whenever it is free, and the thread that handed the batch out takes jobs too
rather than watching.

RUN-JOBS with no pool, or with one job, is a loop on the calling thread. That is
what makes the parallel version of a phase and the serial version the same code,
and therefore what makes comparing them mean anything at all.

Threads come from ACTORS:BLOCKING, because a worker parked on a semaphore is
exactly the case that is allowed to have one, and the count from ACTORS:*WORKERS*
so there is one place that says how wide this image is.")
  (:export #:pool #:make-pool #:stop-pool #:pool-size #:run-jobs #:*pool*
           #:with-pool))
(in-package #:lge2/run/pool)

(defvar *pool* nil)

(defstruct (pool (:constructor %pool))
  (threads '() :type list)
  (jobs #() :type simple-vector)
  (cursor 0 :type sb-ext:word)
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
      (let ((i (sb-ext:atomic-incf (pool-cursor pool))))
        (when (>= i (length jobs)) (return))
        (let ((job (svref jobs i)))
          (when job
            (fault:attempt job "a job in a batch")))))))

(defun %worker (pool)
  (lambda ()
    (loop
      (sb-thread:wait-on-semaphore (pool-start pool))
      (when (pool-stopping pool) (return))
      (%drain pool)
      (sb-thread:signal-semaphore (pool-done pool)))))

(defun make-pool (&optional (workers actors:*workers*))
  (let ((pool (%pool :size workers
                     :start (sb-thread:make-semaphore)
                     :done (sb-thread:make-semaphore))))
    (setf (pool-threads pool)
          (loop :for i :below workers
                :collect (actors:blocking (format nil "pool ~a" i)
                                          (%worker pool))))
    pool))

(defun stop-pool (pool)
  (when pool
    (setf (pool-stopping pool) t)
    (sb-thread:signal-semaphore (pool-start pool) (pool-size pool))
    (dolist (thread (pool-threads pool))
      (handler-case (sb-thread:join-thread thread :timeout 2)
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
          (setf (pool-jobs pool) jobs
                (pool-cursor pool) 0)
          (sb-thread:signal-semaphore (pool-start pool) (pool-size pool))
          (%drain pool)
          (dotimes (i (pool-size pool))
            (sb-thread:wait-on-semaphore (pool-done pool)))
          (setf (pool-jobs pool) #())))
    (length jobs)))

(defmacro with-pool ((&optional (workers 'actors:*workers*)) &body body)
  `(let ((*pool* (make-pool ,workers)))
     (unwind-protect (progn ,@body)
       (stop-pool *pool*))))
