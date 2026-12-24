(defpackage #:lisp-graphics/client/emitter
  (:use #:cl #:jscl/ffi)
  (:import-from #:lisp-graphics/client/js #:say #:+true+)
  (:import-from #:lisp-graphics/wire/frame #:absent-p)
  (:import-from #:lisp-graphics/wire/sound #:emit-id #:emit-name #:emit-stop #:emit-clip #:emit-offset
                #:emit-x #:emit-y #:emit-z
                #:emit-gain #:emit-ref #:emit-rolloff #:emit-occlusion
                #:emit-detune #:emit-fade)
  (:import-from #:lisp-graphics/client/audio #:context #:clock #:ramp #:pin
                #:+least-fade+ #:said #:bus-node #:sound-entry #:entry-bus
                #:entry-gain #:entry-clips #:buffer-of #:want-clip
                #:place #:panner #:on-decode)
  (:import-from #:lisp-graphics/client/play #:pick-clip)
  (:import-from #:lisp-graphics/client/ear #:ear #:on-ear)
  (:documentation "A noise that is being made somewhere, held by name.

FIVE NODES: source, level, muffle, panner, bus. The source is started once and
never restarted while the emitter lives, which is what makes a hum a hum; the
muffle carries occlusion and distance together; the panner is where it is.

AN EMITTER WITH NO POSITION IS A BED and has four of the five. A room tone has
no direction, so a panner would be an HRTF convolution of a direction that does
not exist and an inverse-distance curve dividing by nearly nothing. Keyed by id
rather than by bus, so a game may crossfade two.")
  (:export #:accept-emit #:stop-emitters #:emitters-sounding))
(in-package #:lisp-graphics/client/emitter)

(defvar *emitters* '()
  "Emitter id to (id name source level muffle panner gain occlusion x y z fade url offset bus).
A plain alist rebuilt on write, as every registry in this client is.")

(defvar *wanted* '()
  "Emitter id to the whole EMIT frame, for one whose clip has not decoded yet.
A game declares its emitters in SETUP, so the greeting carries them in the same
breath as the table naming their clips and not one of them can start on
arrival.")

(defparameter +muffled-hz+ 320.0
  "Where the lowpass sits when occlusion is one.

A wall takes the top off a noise; attenuating alone gives a quiet, crisp,
near-sounding one, which reads as a small sound close by. 320 is about where
speech stops being intelligible and a hum keeps its fundamental.")

(defparameter +open-hz+ 20000.0
  "Where the lowpass sits when nothing is in the way: above hearing, so the
filter is doing nothing and there is no branch to write.")

(defparameter +muffled-gain+ 0.35
  "What is left of the level when occlusion is one. Not zero: a wall between you
and a generator does not delete it, and a game that wants an emitter genuinely
inaudible sets its gain rather than lying about the geometry.")

(defparameter +air-half+ 14.0
  "Metres over which the open band is halved by the air alone.

A panner spends distance entirely on level, so a far sound with its gain raised
to compensate is indistinguishable from a near one. What tells a listener how
far away something is, level discounted, is that the top has come off it.")

(defun %corner (occlusion distance)
  "Where the lowpass sits for a sound this occluded and this far off. The lower
of the two and not the product: a wall four rooms away is not muddier than a
wall beside you. NIL distance is a bed, which has no air in front of it."
  (let* ((shut (max 0.0 (min 1.0 occlusion)))
         (wall (+ +open-hz+ (* shut (- +muffled-hz+ +open-hz+))))
         (air (if (null distance)
                  +open-hz+
                  (/ +open-hz+ (+ 1.0 (/ (max 0.0 distance) +air-half+))))))
    (min wall air)))

(defun %occlude (node level occlusion gain distance fade)
  "Put occlusion and distance into the muffle, and occlusion into the level.
Both ends of one number: the lowpass makes it sound like a wall and the gain
makes it a wall thick enough to matter. Ramped, because these arrive from a
game's tick and a gain that steps is a click."
  (ramp (oget node "frequency") (%corner occlusion distance) fade)
  (ramp (oget level "gain")
        (* gain (+ 1.0 (* (max 0.0 (min 1.0 occlusion)) (- +muffled-gain+ 1.0))))
        fade))

(defun %id (h) (nth 0 h))
(defun %name (h) (nth 1 h))
(defun %source (h) (nth 2 h))
(defun %level (h) (nth 3 h))
(defun %muffle (h) (nth 4 h))
(defun %panner (h) (nth 5 h))
(defun %gain (h) (nth 6 h))
(defun %occlusion (h) (nth 7 h))
(defun %x (h) (nth 8 h))
(defun %y (h) (nth 9 h))
(defun %z (h) (nth 10 h))
(defun %fade (h) (nth 11 h))
(defun %url (h) (nth 12 h))
(defun %offset (h) (nth 13 h))
(defun %bus (h) (nth 14 h))

(defun %held (id) (assoc id *emitters* :test #'string=))

(defun emitters-sounding () (length *emitters*))

(defun %reach (h)
  "How far this emitter is from the ear, or NIL for a bed."
  (if (null (%panner h))
      nil
      (let ((at (ear)))
        (let ((dx (- (%x h) (first at)))
              (dy (- (%y h) (second at)))
              (dz (- (%z h) (third at))))
          (sqrt (+ (* dx dx) (* dy dy) (* dz dz)))))))

(defun %re-air ()
  "Work the air absorption out again for every emitter, the ear having moved.
One distance and two automation events each; nothing here builds a node."
  (dolist (h *emitters*)
    (unless (null (%panner h))
      (%occlude (%muffle h) (%level h) (%occlusion h) (%gain h)
                (%reach h) (%fade h)))))

(defun %fade-of (parsed)
  (let ((asked (emit-fade parsed)))
    (if (or (null asked) (< asked 0.0)) 0.0 asked)))

(defun %row (id parsed entry node level muffle at url)
  (list id (emit-name parsed) node level muffle at
        (* (entry-gain entry) (let ((asked (emit-gain parsed)))
                                (if (null asked) 1.0 asked)))
        (let ((occ (emit-occlusion parsed))) (if (null occ) 0.0 occ))
        (emit-x parsed) (emit-y parsed) (emit-z parsed)
        (%fade-of parsed) url (emit-offset parsed) (entry-bus entry)))

(defun %detune (node cents)
  "Shift this source by CENTS. Detune where the browser has it, playbackRate
where it does not; twelve hundred cents is an octave. Zero is left alone."
  (unless (or (null cents) (= cents 0.0))
    (handler-case
        (if (absent-p (oget node "detune"))
            (setf (oget (oget node "playbackRate") "value")
                  (#j:Math:pow 2 (/ cents 1200.0)))
            (setf (oget (oget node "detune") "value") cents))
      (error () nil))))

(defun %tune (held parsed entry)
  "Move and retune an emitter that is already sounding, without restarting it.

An emitter is a state and a game sends that state whenever it changes. Tearing
the source down and building a new one would restart the clip from sample zero,
so a continuous hum would stutter at the tick rate. A bed has no panner and so
nothing to place; it is retuned by this same call."
  (let* ((at (%panner held))
         (row (%row (%id held) parsed entry
                    (%source held) (%level held) (%muffle held) at (%url held)))
         (ref (emit-ref parsed))
         (rolloff (emit-rolloff parsed)))
    (unless (null at)
      (place at (emit-x parsed) (emit-y parsed) (emit-z parsed))
      (unless (null ref) (setf (oget at "refDistance") ref))
      (unless (null rolloff) (setf (oget at "rolloffFactor") rolloff)))
    (%detune (%source held) (emit-detune parsed))
    (setf *emitters* (cons row (remove (%id held) *emitters*
                                       :key #'car :test #'string=)))
    (%occlude (%muffle row) (%level row) (%occlusion row) (%gain row)
              (%reach row) (%fade row))
    row))

(defun %begin (node)
  "Start a looping source somewhere in its own buffer rather than at sample nought.

A loop that is stopped and started -- a footstep loop gated on whether the body
is walking, a hum that came back into range -- otherwise begins on the same
sample every time, so the first footfall of every walk is the same footfall. The
offset is inside the loop, so it goes on looping the whole clip."
  (let ((buffer (oget node "buffer")))
    (handler-case
        (let ((seconds (oget buffer "duration")))
          ((oget node "start") 0 (* (#j:Math:random) seconds)))
      (error () ((oget node "start") 0)))))

(defun %start (id parsed entry url)
  "Build the chain for a new emitter and fade it in. The level is pinned at
nought before the source starts: a buffer source begun at full gain begins
mid-waveform, and that discontinuity is a click."
  (let* ((held (context))
         (node ((oget held "createBufferSource")))
         (level ((oget held "createGain")))
         (muffle ((oget held "createBiquadFilter")))
         (x (emit-x parsed)) (y (emit-y parsed)) (z (emit-z parsed))
         (at (and x y z (panner x y z)))
         (ref (emit-ref parsed))
         (rolloff (emit-rolloff parsed)))
    (unless (null at)
      (unless (null ref) (setf (oget at "refDistance") ref))
      (unless (null rolloff) (setf (oget at "rolloffFactor") rolloff)))
    (setf (oget node "buffer") (buffer-of url))
    (setf (oget node "loop") +true+)
    (setf (oget muffle "type") (jsstring "lowpass"))
    (%detune node (emit-detune parsed))
    (pin (oget level "gain") 0.0)
    ((oget node "connect") level)
    ((oget level "connect") muffle)
    (if (null at)
        ((oget muffle "connect") (bus-node (entry-bus entry)))
        (progn ((oget muffle "connect") at)
               ((oget at "connect") (bus-node (entry-bus entry)))))
    (let ((offset (emit-offset parsed)))
      (if offset
          ((oget node "start") 0 (mod offset (oget (buffer-of url) "duration")))
          (%begin node)))
    (setf *wanted* (remove id *wanted* :key #'car :test #'string=))
    (let ((row (%row id parsed entry node level muffle at url)))
      (setf *emitters* (cons row (remove id *emitters* :key #'car
                                                       :test #'string=)))
      (%occlude muffle level (%occlusion row) (%gain row)
                (%reach row) (%fade row))
      row)))

(defun %stop (id &optional fade)
  "Take an emitter down, over FADE seconds if it asked for any.

stop(when) and not a timer: the source is told the instant to end at on the same
clock the ramp is scheduled against. The registry entry goes immediately, since
an id still in the list is one ACCEPT-EMIT would try to retune."
  (let ((held (%held id))
        (seconds (if (or (null fade) (< fade 0.0)) 0.0 fade)))
    (unless (null held)
      (handler-case
          (progn (ramp (oget (%level held) "gain") 0.0 seconds)
                 ((oget (%source held) "stop")
                  (+ (clock) (max +least-fade+ seconds))))
        (error (e) (say (concatenate 'string "audio: stopping emitter " id
                                     ": " (said e)))))
      (setf *emitters* (remove id *emitters* :key #'car :test #'string=)))
    (setf *wanted* (remove id *wanted* :key #'car :test #'string=))
    id))

(defun stop-emitters ()
  "Silence every emitter. A game leaving a place, or a teardown."
  (dolist (held *emitters*) (%stop (%id held) 0.0))
  (setf *emitters* '() *wanted* '())
  nil)

(defun accept-emit (parsed)
  "One emitter's whole state: start it, move it, muffle it, or stop it.

Which of the four is not a field. STOP is, because stopping is the one thing
that is not a state the frame can describe; everything else follows from whether
this client already holds an emitter under that id. A sound that has not decoded
is remembered in *WANTED* and started by the decode hook."
  (let* ((id (emit-id parsed))
         (name (emit-name parsed)))
    (cond ((null id) nil)
          ((emit-stop parsed) (%stop id (emit-fade parsed)))
          (t
           (let ((entry (sound-entry name))
                 (held (%held id))
                 (clip (emit-clip parsed)))
             (cond
               ((null entry)
                (say (concatenate 'string "audio: emitter " id
                                  " names the sound " name
                                  ", which is not declared"))
                nil)
               ((and held (string= name (%name held))
                     (string= (%bus held) (entry-bus entry))
                     (eql (%offset held) (emit-offset parsed))
                     (eq (null (%panner held)) (null (emit-x parsed)))
                     (if clip (equal (%url held) (nth clip (entry-clips entry)))
                         (member (%url held) (entry-clips entry) :test #'string=)))
                (%tune held parsed entry))
               (t
                (unless (null held) (%stop id (%fade held)))
                (let ((url (if clip (nth clip (entry-clips entry)) (pick-clip (entry-clips entry)))))
                  (cond ((null url) nil)
                        ((null (buffer-of url))
                         (want-clip url)
                         (setf *wanted*
                               (cons (cons id parsed)
                                     (remove id *wanted* :key #'car
                                                         :test #'string=)))
                         nil)
                        (t (%start id parsed entry url)))))))))))

(defun %decoded (url)
  (dolist (want (copy-list *wanted*))
    (let* ((parsed (cdr want))
           (entry (sound-entry (emit-name parsed))))
      (unless (null entry)
        (when (member url (entry-clips entry) :test #'string=)
          (setf *wanted* (remove (car want) *wanted*
                                 :key #'car :test #'string=))
          (accept-emit parsed))))))

(on-decode :emitters #'%decoded)
(on-ear :emitters #'%re-air)
