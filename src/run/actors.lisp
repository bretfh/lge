(defpackage #:lge2/run/actors
  (:use #:cl)
  (:local-nicknames (#:d #:lge2/data) (#:fault #:lge2/run/fault))
  (:documentation "One actor system for the image. Everything that runs is on
it: the wheel, the pools, every actor. There is no second clock and no thread
that sleeps in a loop. Adapted from pine/src/run/actors.lisp.

Three properties of sento 3.4.2 are what this file's shape is about. The wheel
is one thread for the whole image and runs each callback inline, so a slow
callback blocks every other timer and the missed ticks are dropped rather than
caught up: OFF-WHEEL moves the work. SCHEDULE-RECURRING re-arms itself after the
callback returns, so its period is the delay plus however long the body took and
the error accumulates: REPEAT hands the body the elapsed seconds instead of
pretending. And the wheel wraps a callback in a bare IGNORE-ERRORS, so
everything goes through FAULT:ATTEMPT first.

A room's tick does not use REPEAT. It schedules a thunk that only TELLs the room
actor, because a TELL is a queue push and allocates nothing, where SENTO.TASKS
creates an actor per call and ACTOR-OF scans its context linearly for a name
clash.")
  (:export #:boot #:leave #:actors #:system #:runningp
           #:pool #:pools #:dispatcher-for #:*pools* #:*workers* #:*soonest*
           #:repeat #:after #:cancel #:ticks #:blocking #:off-wheel))
(in-package #:lge2/run/actors)

(defvar *actors* nil)
(defvar *wheel* nil)
(defvar *ticks* (d:table))
(defparameter *soonest* 0.005
  "The finest interval the wheel is asked for, in seconds, and also its
resolution. A delay that is not a multiple of it rounds up to one, so this is
the ceiling on anything scheduled here.")
(defvar *workers*
  (max 2 (1- (or (ignore-errors
                  (parse-integer (uiop:run-program '("nproc")
                                                   :output '(:string :stripped t))))
                 4))))
(defvar *pools* (d:table)
  "The dispatchers this image will have, by name. Sento fixes them when the
system is made, so a subsystem wanting work of its own kept off everybody
else's asks for one before boot.")

(defun pool (name workers)
  (d:keep! *pools* name workers)
  name)

(defun pools ()
  (d:all *pools*))

(defun dispatcher-for (name)
  "The dispatcher an actor asks for, if this image has it. A subsystem loaded
after boot runs on the shared pool until the next start rather than refusing to
run at all."
  (if (or (member name '(:shared :pinned)) (d:at (pools) name))
      name
      :shared))

(defun %config ()
  (list :dispatchers
        (list* :shared (list :workers *workers* :strategy :random)
               (loop :for (name . workers) :in (d:pairs (pools))
                     :append (list name (list :workers workers
                                              :strategy :random))))
        :scheduler (list :enabled :true :max-size 1000
                         :resolution (max 1 (round (* 1000 *soonest*))))))

(defun actors () *actors*)

(defun system () *actors*)

(defun runningp () (and *actors* t))

(defun boot ()
  (let ((sys (sento.actor-system:make-actor-system (%config))))
    (setf *actors* sys
          *wheel* (sento.actor-system:scheduler sys))
    sys))

(defun leave ()
  (dolist (name (ticks)) (cancel name))
  (let ((sys *actors*))
    (when sys
      (handler-case (sento.actor-context:shutdown sys :wait t)
        (error (c) (fault:report c "shutting the actor system down")))))
  (setf *actors* nil
        *wheel* nil)
  t)

(defun ticks ()
  (d:keys (d:all *ticks*)))

(defun off-wheel (thunk what)
  "THUNK wrapped so it runs somewhere other than the wheel thread, and so that
throwing does not lose it."
  (lambda ()
    (let ((sys *actors*))
      (flet ((run () (fault:attempt thunk what)))
        (if sys
            (sento.tasks:with-context (sys)
              (sento.tasks:task-start #'run))
            (run))))))

(defun cancel (name)
  (let ((had (d:at (d:all *ticks*) name)))
    (when (and had *wheel*)
      (handler-case (sento.wheel-timer:cancel *wheel* had)
        (error () nil))
      (d:drop! *ticks* name))
    name))

(defun repeat (seconds thunk &key (as (gensym "REPEAT-")) (what "a tick"))
  "Run THUNK every SECONDS under the name AS, handing it the seconds that
actually elapsed since it last ran.

The elapsed number is the point. The wheel re-arms after the body returns, so
the period is always at least SECONDS and usually more, and a body assuming it
ran on time drifts against real time by however long it has been taking. Asking
again under one name replaces what was there."
  (when *wheel*
    (cancel as)
    (let ((signature (gensym "LGE2-REPEAT-"))
          (seconds (max seconds *soonest*))
          (last (d:box (get-internal-real-time))))
      (flet ((elapsed ()
               (let ((now (get-internal-real-time))
                     (then (d:held last)))
                 (d:put! last now)
                 (/ (float (- now then) 1d0) internal-time-units-per-second))))
        (sento.wheel-timer:schedule-recurring
         *wheel* seconds seconds
         (off-wheel (lambda () (funcall thunk (elapsed))) what)
         signature))
      (d:keep! *ticks* as signature)
      as)))

(defun after (seconds thunk &key (what "a delay"))
  (when *wheel*
    (sento.wheel-timer:schedule-once *wheel* (max seconds *soonest*)
                                     (off-wheel thunk what))))

(defun blocking (name thunk)
  "A thread, for something that blocks: a socket read, a child's stdout.
Everything else is an actor or a tick."
  (bordeaux-threads:make-thread thunk :name (format nil "lge2 ~a" name)))
