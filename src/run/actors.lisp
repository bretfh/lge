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
           #:repeat #:after #:cancel #:ticks #:blocking #:off-wheel
           #:quantised))
(in-package #:lge2/run/actors)

(defvar *actors* nil)
(defvar *wheel* nil)
(defvar *ticks* (d:table))
(defvar *runners* (d:table))
(defparameter *soonest* 0.001
  "The wheel's resolution, in seconds, and the finest interval it can be asked
for. One millisecond so that a rate anybody would pick lands on a whole number
of ticks: at five, sixty hertz is 16.67ms, which is not a multiple of anything.")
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
        :scheduler (list :enabled :true :max-size 4096
                         :resolution (max 1 (round (* 1000 *soonest*))))))

(defun actors () *actors*)

(defun system () *actors*)

(defun runningp () (and *actors* t))

(defun boot ()
  "The actor system, made if there is not one and answered if there is.

BOOTING TWICE USED TO ORPHAN A SYSTEM. This unconditionally made a second one
and overwrote the reference to the first, which left its wheel thread and every
pinned actor running with nothing able to reach them: LEAVE only shuts down
whatever the reference currently holds. Two ticks then broadcast into one
registry and the frames interleave. Answering the running one instead makes
starting a game twice a no-op here rather than a leak, which is what a REPL
does by accident all day."
  (or *actors*
      (let ((sys (sento.actor-system:make-actor-system (%config))))
        (setf *actors* sys
              *wheel* (sento.actor-system:scheduler sys))
        sys)))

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

(defun quantised (seconds)
  "SECONDS as a whole number of wheel ticks, and never zero of them.

The wheel turns a delay into ticks by dividing milliseconds by its resolution
and declaring the answer an integer. In Lisp that division is exact, so a delay
that is not a multiple of the resolution is a ratio, and a ratio in a
(the integer ...) position is a type error raised inside the timer with the
caller nowhere in the backtrace. Sixty ticks a second on a five millisecond
wheel is 17/5, and that is how this was found."
  (* (max 1 (round (/ seconds *soonest*))) *soonest*))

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
  (let ((had (d:at (d:all *ticks*) name))
        (runner (d:at (d:all *runners*) name)))
    (when had
      (d:put! (cdr had) nil)
      (when *wheel*
        (handler-case (sento.wheel-timer:cancel *wheel* (car had))
          (error () nil)))
      (d:drop! *ticks* name))
    (when runner
      (handler-case (sento.actor-cell:stop runner) (error () nil))
      (d:drop! *runners* name))
    name))

(defun %runner (as thunk what)
  "One pinned actor to run one repeating body on.

Made once and told a message per firing. The obvious implementation -- hand each
firing to SENTO.TASKS -- creates an actor per tick on the shared dispatcher, and
that dispatcher is also what carries every other message in the image. At sixty
a second it saturates the pool and the system stops answering: sockets go quiet,
nothing throws, and it reads exactly like a server that stopped sending. Pinned,
because this actor is meant to have a thread rather than share one."
  (sento.actor-context:actor-of
   *actors*
   :name (format nil "lge2 tick ~a" as)
   :dispatcher :pinned
   :receive (lambda (seconds)
              (fault:attempt (lambda () (funcall thunk seconds)) what)
              nil)))

(defun repeat (seconds thunk &key (as (gensym "REPEAT-")) (what "a tick"))
  "Run THUNK every SECONDS under the name AS, handing it the seconds that
actually elapsed since it last ran, as a SINGLE-FLOAT.

Single because everything downstream of a tick is single: that is what the wire
carries, what SCALAR shims, and what a game's arrays are declared as. Handing a
double instead promotes a game's arithmetic one multiply at a time until it
writes one into an array that cannot hold it, which is a type error a very long
way from here.

The elapsed number is the point. A body assuming it ran on time drifts against
real time by however long the wheel was late, and the wheel is always late.

RE-ARMED AGAINST A DEADLINE AND NOT RE-ARMED BY THE WHEEL. Sento's recurring
timer schedules the next firing after the last one returns, for DELAY, and the
wheel counts that delay in sleeps of a millisecond that each take about 1.2 --
so sixty a second was measured at forty-seven, and a game's whole simulation
ran a fifth slow while the page drew at sixty and found no new frame every
fifth draw. Here each firing computes the next absolute deadline and asks the
wheel for the time left to it, so a late firing asks for less and the mean
period is SECONDS to the wheel's resolution, whatever a wheel tick costs.

A firing whose predecessor has not finished is DROPPED rather than queued. A
game that has fallen behind wants the next tick, not all the ones it missed, and
a mailbox that grows without bound is how falling behind turns into running out
of memory. Asking again under one name replaces what was there.

THUNK IS CALLED, NOT CLOSED OVER, and a game should hand this a symbol or a
generic rather than a function object. A closure over #'TICK holds the function
as it was when this was called, so redefining TICK at the REPL changes nothing
while everything TICK calls updates immediately -- which is the worst shape a
staleness can have, because the parts that work convince you the part that does
not is something else."
  (unless *wheel*
    (error "there is no wheel to repeat ~a on; the actor system is not booted. ~
            This used to answer NIL in silence, and a game whose tick was never ~
            registered looks exactly like a game whose tick does nothing"
           as))
  (progn
    (cancel as)
    (let* ((signature (gensym "LGE2-REPEAT-"))
           (period (max 1 (round (* seconds internal-time-units-per-second))))
           (least (round (* *soonest* internal-time-units-per-second)))
           (deadline (d:box (+ (get-internal-real-time) period)))
           (live (d:box t))
           (last (d:box (get-internal-real-time)))
           (busy (d:box nil))
           (runner (%runner as
                            (lambda (elapsed)
                              (unwind-protect (funcall thunk elapsed)
                                (d:put! busy nil)))
                            what)))
      (d:keep! *runners* as runner)
      (labels ((arm ()
                 (let ((wait (max least (- (d:held deadline)
                                           (get-internal-real-time)))))
                   (sento.wheel-timer:schedule-once
                    *wheel* (/ wait internal-time-units-per-second) #'fire
                    :sig signature :reuse-sig t)))
               (fire ()
                 (when (d:held live)
                   (let ((now (get-internal-real-time)))
                     (loop :do (d:put! deadline (+ (d:held deadline) period))
                           :while (<= (d:held deadline) now))
                     (unless (d:held busy)
                       (d:put! busy t)
                       (let ((then (d:held last)))
                         (d:put! last now)
                         (sento.actor:tell
                          runner
                          (float (/ (- now then) internal-time-units-per-second)
                                 1.0)))))
                   (arm))))
        (arm))
      (d:keep! *ticks* as (cons signature live))
      as)))

(defun after (seconds thunk &key (what "a delay"))
  (unless *wheel*
    (error "there is no wheel to run ~a on; the actor system is not booted" what))
  (progn
    (sento.wheel-timer:schedule-once *wheel* (quantised seconds)
                                     (off-wheel thunk what))))

(defun blocking (name thunk)
  "A thread, for something that blocks: a socket read, a child's stdout.
Everything else is an actor or a tick."
  (bordeaux-threads:make-thread thunk :name (format nil "lge2 ~a" name)))
