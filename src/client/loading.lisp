(defpackage #:lisp-graphics/client/loading
  (:use #:cl)
  (:documentation "How much of what was named has actually arrived.

TWO FETCH PATHS COUNT INTO ONE TALLY AND THAT IS THE WHOLE REASON THIS FILE
EXISTS. Meshes and pictures go through LISP-GRAPHICS/CLIENT/ASSET, which holds their
octets in a cache and already counts what is outstanding so the renderer can
tell late from missing. Clips and impulse responses do not: LISP-GRAPHICS/CLIENT/AUDIO
fetches its own bytes, decodes them and keeps the AudioBuffer rather than the
octets, so routing it through the other cache would retain megabytes of raw
audio nobody will read again. Measured on horror-v2, the split is 15 assets one
way and 96 the other -- so a count taken from either side alone is wrong by most
of the connection, and the two counters have to be added rather than chosen
between.

A NUMBER THAT ONLY GOES UP, AND ONE THAT SAYS WHEN IT MOVED. LISP-GRAPHICS/CLIENT/RUN
sends a frame when the tally changes and not on a timer, so what it needs is a
cheap way to ask whether anything happened since the last frame: MOVED is that,
and it is bumped by every recorder here. Comparing the counts themselves would
work and would be four comparisons instead of one.

THE CLOCK IS HERE BECAUSE THE PAGE IS WHAT WANTS TO READ IT. How long the load
has been going, how fast the line is actually delivering and how much longer it
has to go are the three numbers a loading screen is drawn out of, and all three
are arithmetic over what is already counted here -- so a game asks this file
rather than timing the wall itself and getting a different answer from the one
the server is being told. It is frozen the moment the announced set is settled:
a page that goes on counting after the load has finished is a page reporting how
long it has been open.

Date.now and not the frame stamp. The stamp requestAnimationFrame hands the loop
is milliseconds since the page loaded, which is the right kind of number and is
in the wrong file: nothing on either fetch path is called from the loop, and a
recorder that had to be handed a time by its caller would be a recorder every
caller could forget to hand one to.

LOST IS COUNTED AND IS NOT AN ERROR HERE. Every failure path in both fetchers
already says what went wrong, on the page, by name. What this adds is arithmetic:
a fetch that failed is never going to arrive, so a server waiting for HELD to
reach the number it announced would wait forever. HELD plus LOST is the question
that terminates.")
  (:export #:ask #:land #:drop #:held #:octets #:waiting #:lost #:moved
           #:expect #:expected #:expected-octets #:fraction
           #:millis #:seconds #:rate #:remaining #:donep #:forget-all))
(in-package #:lisp-graphics/client/loading)

(defvar *asked* 0)
(defvar *held* 0)
(defvar *octets* 0)
(defvar *lost* 0)
(defvar *moved* 0)
(defvar *expected* 0)
(defvar *expected-octets* 0)
(defvar *told* nil)
(defvar *first* nil)
(defvar *took* nil)

(defun %now () (#j:Date:now))

(defun donep ()
  "Whether everything the server announced has settled, one way or the other.

FALSE UNTIL THE SERVER HAS SAID WHAT IS COMING, and that is the case this is
mostly asked about. Between the socket opening and the LOADING frame the client
knows nothing at all -- not that it is missing anything, and not that it is not
-- and a caller reading a bare count would read zero of zero and conclude the
load had finished before it had been described.

A game that ships no assets is done the moment it is told so: LOADING carries a
count of nought, *TOLD* goes true, and nought of nought is settled."
  (and *told* (>= (+ *held* *lost*) *expected*)))

(defun %moved ()
  (when (null *first*) (setf *first* (%now)))
  (setf *moved* (+ *moved* 1))
  (when (and (null *took*) (donep))
    (setf *took* (- (%now) *first*))))

(defun ask ()
  "One fetch has gone out."
  (setf *asked* (+ *asked* 1))
  (%moved))

(defun land (n)
  "A fetch answered with N octets."
  (setf *held* (+ *held* 1)
        *octets* (+ *octets* n))
  (%moved))

(defun drop ()
  "A fetch will not be answered."
  (setf *lost* (+ *lost* 1))
  (%moved))

(defun expect (assets octets)
  "What the server says is coming. Held so a page can draw a bar out of it, and
so a LOADING frame is a frame something handles rather than a line in the log."
  (setf *expected* assets *expected-octets* octets *told* t)
  (%moved))

(defun expected () *expected*)

(defun expected-octets () *expected-octets*)

(defun fraction ()
  "How much of the announced set has settled, nought to one.

ONE WHEN NOTHING WAS ANNOUNCED, because a page told nothing is coming is a page
with nothing to wait for. Zero would be a loading bar that never fills on a game
that has no assets at all."
  (if (<= *expected* 0)
      1.0
      (let ((f (/ (+ *held* *lost*) *expected*)))
        (if (> f 1.0) 1.0 f))))

(defun held () *held*)

(defun octets () *octets*)

(defun lost () *lost*)

(defun waiting ()
  "Fetches gone out and neither answered nor given up on.

Derived rather than kept, because a fourth counter decremented on two paths is a
fourth counter that can disagree with the three above it."
  (let ((n (- *asked* *held* *lost*)))
    (if (< n 0) 0 n)))

(defun moved () *moved*)

(defun millis ()
  "Milliseconds since the load began, frozen at the moment it finished.

Zero before anything has happened, which is what a page has to draw before its
first frame anyway."
  (cond (*took* *took*)
        (*first* (- (%now) *first*))
        (t 0)))

(defun seconds () (/ (millis) 1000))

(defun rate ()
  "Octets a second, over the whole load so far, or 0 before there is one.

The average and not an instantaneous figure: what a loading screen does with
this is estimate what is left, and an estimate that jumps with every burst of
packets is an estimate that reads as a broken bar."
  (let ((ms (millis)))
    (if (> ms 0) (/ (* *octets* 1000) ms) 0)))

(defun remaining ()
  "Seconds still to go at the rate so far, or NIL when there is no way to say.

NIL AND NOT ZERO for a load that has not started or has nothing left, because
those two are different things to draw and a caller told zero cannot tell them
apart."
  (let ((left (- *expected-octets* *octets*))
        (speed (rate)))
    (if (and (> left 0) (> speed 0)) (/ left speed) nil)))

(defun forget-all ()
  "Start again, for a page that wants to measure a second load from zero.

Nothing in the engine calls it. A reconnect does not: the browser answers a
second fetch of a content-addressed URL out of its own cache, so what is already
held is still held and a tally reset to zero would report a load that is not
happening."
  (setf *asked* 0 *held* 0 *octets* 0 *lost* 0 *first* nil *took* nil)
  (%moved))
