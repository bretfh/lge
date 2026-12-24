(defpackage #:lisp-graphics/audio/throttle
  (:use #:cl)
  (:documentation "How often one thing may make one sound, and nothing else.

THIS IS THE ONE PIECE OF AUDIO POLICY THAT RUNS IN BOTH IMAGES, and it is here
rather than in the client because it has to be countable. Nothing about audio
can be heard from a headless browser, so the only way to know that a throttle
skips rather than stops, and that it counts sources apart, is to run the
decision in a test and count what it answered. It is therefore plain Common
Lisp over an alist: no FFI, no timer, and no clock of its own. The caller says
what time it is, in milliseconds, because on the browser that clock is
performance.now and in a test it is whatever the test says.

IT SKIPS. IT DOES NOT STOP. lge/client/audio.lisp:36-39 kept one slot per sound
and PAUSED whatever was in it before starting the next clip, so a throttled
sound could never overlap itself at all -- a hit at 0 ms and a hit at 400 ms
with a 150 ms minimum cut the first one off mid-clip even though it was long
past being throttled. A minimum interval means do not START another one yet; it
does not mean silence the one already sounding. ALLOW-PLAY answers NIL and its
caller creates no node. Nothing that is already playing is reachable from this
file at all, which is the strongest form of that guarantee available.

IT IS PER SOURCE AND NOT PER NAME. That same slot was global to the name, so
two monsters landing blows a tenth of a second apart made ONE sound between
them and the second blow was silent for a reason no player could ever see. The
key here is the name AND whoever asked for it, so one goblin swinging twice
inside the interval is throttled and two goblins swinging once each are not.

THE INTERVAL IS NOT THE CALLER'S TO CHOOSE. It is declared with the sound in
src/audio/sound.lisp and travels in the sounds frame; the client passes what the
declaration said. That much lge had right, and it is kept.

A SOURCE IS A STRING AND MAY BE ABSENT. An absent source is its own key and not
a wildcard: a play with nobody behind it is the whole world's one throttle for
that name, which is what a UI click or a piece of music wants. Entity ids arrive
as strings because that is what the wire carries and because this file has no
business knowing that a source is an entity.")
  (:export #:allow-play #:forget-plays #:forget-source #:throttle-key #:plays))
(in-package #:lisp-graphics/audio/throttle)

(defvar *plays* '()
  "Entries of (key source stamp), most recently allowed first. Rebuilt on write
rather than mutated in place, which is how every registry in this client is kept
and which nothing has ever had to find out about JSCL's SETF expanders.

An alist and not a hash table for the reason every registry in the client is one:
this file is cross-compiled and the client holds none of its own hash tables.
The list is one entry per (name, source) pair that has ever been heard, which is
why FORGET-SOURCE exists -- a game that spawns and kills for an hour should hand
back the keys of the dead rather than grow this without bound.")

(defun %said (source)
  "SOURCE as the string it is keyed under. Absent is its own key, not a wildcard."
  (if source source ""))

(defun throttle-key (name source)
  "The key NAME asked for by SOURCE throttles under.

One string and not a cons, because the client's every lookup is an ASSOC with
STRING= and there is no evidence JSCL's EQUAL does the right thing on a cons of
two strings. The separator is a slash, which no sound name has any reason to
carry and which nothing here parses back out."
  (concatenate 'string name "/" (%said source)))

(defun plays ()
  "How many (name, source) pairs are being remembered. For a test to count."
  (length *plays*))

(defun allow-play (name source now interval)
  "Whether SOURCE may start NAME at NOW, given that it must leave INTERVAL
milliseconds between its own plays of that sound. Records the play if it may.

Answers T or NIL and touches nothing else. A caller that gets NIL makes no node,
which is the whole of the skip: what is already sounding goes on sounding.

An INTERVAL of zero or less always answers T, which is the common case and costs
one comparison. NOW going backwards -- a clock reset, a test rewinding -- also
answers T rather than locking the sound out until the clock catches up."
  (if (not (plusp interval))
      t
      (let* ((key (throttle-key name source))
             (held (assoc key *plays* :test #'string=)))
        (if (and held (<= (third held) now) (< now (fourth held)))
            nil
            (progn
              (setf *plays*
                    (cons (list key (%said source) now (+ now interval))
                          (remove-if (lambda (e)
                                       (or (string= key (first e))
                                           (< now (third e))
                                           (<= (fourth e) now)))
                                     *plays*)))
              t)))))

(defun forget-source (source)
  "Drop everything SOURCE was being throttled on. What a game calls when the
thing making the noises stops existing."
  (setf *plays* (remove (%said source) *plays* :key #'second :test #'string=))
  nil)

(defun forget-plays ()
  "Forget every throttle. The next play of anything by anyone is allowed."
  (setf *plays* '())
  nil)
