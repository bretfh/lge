(defpackage #:lisp-graphics/ecs/command
  (:use #:cl)
  (:local-nicknames (#:d #:lisp-graphics/data)
                    (#:fault #:lisp-graphics/run/fault)
                    (#:store #:lisp-graphics/ecs/store)
                    (#:world #:lisp-graphics/ecs/world)
                    (#:component #:lisp-graphics/ecs/component))
  (:documentation "Structural change, held until the wave is over.

A system may not spawn, kill, add or drop while a wave is running. DO-ENTITIES
hoists every column and count out of its loop, so growing a store replaces an
array something else is already reading; and two workers touching one store's
sparse set at once is a race whatever the arrays are. So the work is written
down and done afterwards, on one thread, with nothing else running.

TWO THINGS THAT ARE NOT LIKE LGE'S *DEFERRED*, both forced by this being an ECS
rather than a room.

Structural change is ALWAYS deferred inside a phase, in both paths. lge's
DEFER-SFX does the thing immediately when there is no pool because that is
observationally identical; here it is not, because an immediate ADD is visible
to the next system in the same wave and a deferred one is not. What a pool
changes is how many buffers there are, not whether there is one.

And a buffer belongs to a JOB, not to a worker. Which worker ran which job is
nondeterministic by construction -- that is what claiming rather than dealing
means -- so merging per-worker buffers has no order anything could agree on.
Per job, merged in job order, is the same every time.")
  (:export #:*buffer* #:buffer #:make-buffer #:reset #:settle #:pending
           #:spawn #:kill #:add #:drop #:later #:deferring-p))
(in-package #:lisp-graphics/ecs/command)

(defconstant +spawn+ 0)
(defconstant +kill+ 1)
(defconstant +add+ 2)
(defconstant +drop+ 3)
(defconstant +later+ 4)

(defvar *buffer* nil
  "The buffer for the job this thread is running, or NIL outside a phase.")

(defvar *buffers* (d:box #())
  "One per job slot, kept between waves. Sixty ticks a second times a wave times
a job is enough fresh vectors to matter, and a buffer that outlives the tick
costs nothing to hold.")

(defstruct (buffer (:constructor make-buffer ()))
  (ops (make-array 64 :adjustable t :fill-pointer 0)))

(defun deferring-p ()
  (and *buffer* t))

(defun %push (&rest args)
  (let ((ops (buffer-ops *buffer*)))
    (dolist (a args) (vector-push-extend a ops))))

(defun %add-now (name e values)
  (let* ((c (component:named name))
         (s (world:store-of (component:id-of c)))
         (r (store:add-row s e)))
    (loop :for i :below (length (component:fields-of c))
          :for v :in values
          :do (setf (aref (svref (store:store-columns s) i) r) v))
    e))

(defun %drop-now (name e)
  (let ((c (component:named name)))
    (store:drop-row (world:store-of (component:id-of c)) e)))

(defun reset (slots)
  "Give every job slot an empty buffer, making any that are missing."
  (let ((all (d:held *buffers*)))
    (when (< (length all) slots)
      (let ((grown (make-array slots)))
        (dotimes (i slots)
          (setf (aref grown i) (if (< i (length all)) (aref all i) (make-buffer))))
        (d:put! *buffers* grown)
        (setf all grown)))
    (dotimes (i slots all)
      (setf (fill-pointer (buffer-ops (aref all i))) 0))))

(defun pending ()
  (loop :for b :across (d:held *buffers*) :sum (fill-pointer (buffer-ops b))))

(defun spawn ()
  "A new entity, now if nothing is running and at the end of the wave if
something is.

Answers NIL while deferring. An index handed out mid-wave would have to come
from an atomic bump, and which job got which number would then depend on who
reached it first, which is the one thing this design is against. A system that
needs to say something about what it made says it in a LATER."
  (if *buffer*
      (progn (%push +spawn+) nil)
      (world:spawn)))

(defun kill (e)
  (if *buffer*
      (%push +kill+ e)
      (world:kill e))
  e)

(defun add (name e values)
  "Give E the component NAME, with VALUES in field order."
  (if *buffer*
      (%push +add+ e (cons name values))
      (%add-now name e values))
  e)

(defun drop (name e)
  (if *buffer*
      (%push +drop+ e name)
      (%drop-now name e))
  e)

(defun later (thunk)
  "Run THUNK when the wave is over. The documented slow path for anything this
vocabulary does not cover: a sound, a broadcast, a line in a log."
  (if *buffer*
      (%push +later+ thunk)
      (funcall thunk))
  t)

(defun %run (b)
  (let ((ops (buffer-ops b))
        (i 0))
    (loop :while (< i (fill-pointer ops))
          :do (let ((tag (aref ops i)))
                (cond ((eql tag +spawn+)
                       (world:spawn)
                       (incf i))
                      ((eql tag +kill+)
                       (world:kill (aref ops (1+ i)))
                       (incf i 2))
                      ((eql tag +add+)
                       (let ((e (aref ops (1+ i)))
                             (what (aref ops (+ i 2))))
                         (%add-now (car what) e (cdr what)))
                       (incf i 3))
                      ((eql tag +drop+)
                       (%drop-now (aref ops (+ i 2)) (aref ops (1+ i)))
                       (incf i 3))
                      ((eql tag +later+)
                       (fault:attempt (aref ops (1+ i)) "deferred work")
                       (incf i 2))
                      (t (error "a command buffer holds ~s, which is not a command"
                                tag)))))))

(defun settle (slots)
  "Empty the buffers, on one thread, with nothing else running.

In slot order and then in the order each job wrote them, so a kill and an add
racing on one entity resolve the same way every time."
  (let ((all (d:held *buffers*)))
    (dotimes (i (min slots (length all)))
      (%run (aref all i)))))
