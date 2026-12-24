(defpackage #:lisp-graphics/ecs/schedule
  (:use #:cl)
  (:local-nicknames (#:d #:lisp-graphics/data)
                    (#:pool #:lisp-graphics/run/pool)
                    (#:iterate #:lisp-graphics/ecs/iterate)
                    (#:world #:lisp-graphics/ecs/world)
                    (#:command #:lisp-graphics/ecs/command)
                    (#:system #:lisp-graphics/ecs/system))
  (:documentation "Which systems may run at the same time, worked out from what
they said they touch.

Two systems conflict if one writes what the other reads, or if they write the
same thing. Reading the same thing is not a conflict, which is what makes the
common case parallel at all.

Waves come from LEVELLING OVER A SORTED LIST, not from packing systems into the
first wave that will take them. A system's level is one past the highest level of
anything earlier in sorted order that it conflicts with. Two properties follow
and both are the point: no two systems in a wave conflict, so a wave is
order-independent by construction; and of any two that do conflict, the earlier
in sorted order lands in an earlier wave, so running the waves in order IS
running the sorted list one at a time. That equivalence is what the parallel
check compares against -- the serial reference is not a second algorithm, it is
these same jobs on one thread.

Packing would also be deterministic and would not have that property, so there
would be nothing to diff against.")
  (:export #:simulation #:waves #:schedule #:run-phase #:run-tick #:*splits*
           #:conflictp #:forget-schedules))
(in-package #:lisp-graphics/ecs/schedule)

(defvar *cache* (d:table))
(defvar *cached-epoch* (d:box -1))
(defvar *slots* (d:box #()))
(defparameter *splits* 1
  "How many pieces a splittable system's range is cut into.

A property of the run and not of the pool: the same jobs exist whether or not
there is a pool, and only who runs them differs. That is what lets a serial run
and a pooled run be compared at all.")

(defun forget-schedules ()
  (d:clear! *cache*))

(defun conflictp (a b)
  (or (intersection (system:sys-writes a) (system:sys-reads b))
      (intersection (system:sys-writes a) (system:sys-writes b))
      (intersection (system:sys-writes b) (system:sys-reads a))))

(defun waves (systems)
  "SYSTEMS grouped into what may run at the same time."
  (let* ((all (coerce systems 'vector))
         (n (length all))
         (level (make-array (max n 1) :element-type 'fixnum :initial-element 0)))
    (dotimes (i n)
      (dotimes (j i)
        (when (conflictp (aref all j) (aref all i))
          (setf (aref level i) (max (aref level i) (1+ (aref level j)))))))
    (loop :for k :from 0 :below (if (zerop n) 0 (1+ (reduce #'max level :end n)))
          :for wave := (loop :for i :below n
                             :when (= k (aref level i)) :collect (aref all i))
          :when wave :collect wave)))

(defun %fresh ()
  (let ((now (d:held system:*epoch*)))
    (unless (eql now (d:held *cached-epoch*))
      (forget-schedules)
      (d:put! *cached-epoch* now))))

(defun schedule (which)
  "The waves of phase WHICH, worked out once and kept until a declaration moves."
  (%fresh)
  (or (d:at (d:all *cache*) which)
      (d:keep! *cache* which (waves (system:in-phase which)))))

(defun %jobs (wave dt)
  "One thunk per piece of work in WAVE.

A splittable system contributes *SPLITS* of them and one that is not contributes
one, so a phase holding a single wide system still fills the pool.

The world is captured here and rebound inside each job. A dynamic binding
belongs to the thread that made it, so a job handed to a pool worker would
otherwise look at whatever WORLD:*WORLD* happens to hold globally -- which is
how a pooled run and a serial run of the same world came out different on the
very first tick."
  (let ((here world:*world*)
        (pieces *splits*)
        (slot -1))
    (flet ((next () (incf slot)))
      (loop :for s :in wave
            :append (if (system:sys-split s)
                        (loop :for k :below pieces
                              :collect (let ((s s) (k k) (mine (next)))
                                         (lambda ()
                                           (let ((world:*world* here)
                                                 (command:*buffer*
                                                   (aref (buffers) mine))
                                                 (iterate:*slice* (cons k pieces)))
                                             (funcall (system:sys-run s) dt)))))
                        (list (let ((s s) (mine (next)))
                                (lambda ()
                                  (let ((world:*world* here)
                                        (command:*buffer* (aref (buffers) mine))
                                        (iterate:*slice* nil))
                                    (funcall (system:sys-run s) dt))))))))))

(defun slots-in (wave)
  (loop :for s :in wave :sum (if (system:sys-split s) *splits* 1)))

(defun buffers ()
  (d:held *slots*))

(defun run-phase (which dt)
  "Every wave of the phase, and the buffers emptied between them.

Settling at a WAVE boundary and not a phase boundary: the boundary is already a
barrier, so it costs nothing, and it means a system in the second wave sees what
the first one made. Identical in the serial path, because the wave list is the
same list."
  (dolist (wave (schedule which))
    (let ((n (slots-in wave)))
      (d:put! *slots* (command:reset n))
      (pool:run-jobs (%jobs wave dt))
      (command:settle n))))

(defun run-tick (dt)
  "Every phase, in the order they declared."
  (dolist (which (system:phase-order))
    (run-phase which dt)))

(defclass simulation (lisp-graphics/core:node) ()
  (:documentation "Attach once to advance the image's registered ECS phases."))
(defmethod lisp-graphics/core:advance ((node simulation) seconds)
  (run-tick seconds)
  (lisp-graphics/core:invalidate node))
