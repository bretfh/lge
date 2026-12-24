(defpackage #:lisp-graphics/client/play
  (:use #:cl #:jscl/ffi)
  (:import-from #:lisp-graphics/client/js #:say #:+true+)
  (:import-from #:lisp-graphics/wire/sound #:play-name #:play-source #:play-gain
                #:play-x #:play-y #:play-z #:mix-bus #:mix-gain)
  (:import-from #:lisp-graphics/audio/throttle #:allow-play)
  (:import-from #:lisp-graphics/client/audio #:context #:said #:now #:master #:*master*
                #:*buses* #:bus-node #:sound-entry #:entry-bus #:entry-gain
                #:entry-clips #:interval-of #:loops-p #:buffer-of #:want-clip
                #:panner #:on-decode)
  (:documentation "A sound being made: one-shots, the loop each bus carries,
and the level of each bus. What a PLAY or a MIX frame reaches.")
  (:export #:pick-clip #:accept-play #:stop-loops #:bus-gain #:set-bus
           #:set-master #:accept-mix))
(in-package #:lisp-graphics/client/play)

(defvar *loops* '()
  "Bus name to (bus url node). The URL is what a repeat request is compared
against; holding the node alone is lge's bug 4.")

(defvar *wanted* '()
  "Bus name to the sound name a loop was asked for before its clip had decoded.
Without this the request is lost and the music never starts, which is bug 1's
symptom and not bug 1.")

(defun pick-clip (urls)
  "One of URLS at random: the cheap variation lge is right about. MIN and not
trust, because an index off the end is NTH answering NIL, a silent play."
  (if (null urls)
      nil
      (nth (min (- (length urls) 1)
                (floor (* (#j:Math:random) (length urls))))
           urls)))

(defun %sound-node (entry parsed url)
  "One play: SOURCE, GAIN, PANNER, BUS, MASTER.

The per-play gain is the declared gain times what the frame asked for, and it is
a node of its own: the bus is shared and live, which is what makes SET-BUS reach
a sound already playing, and a per-play level written into it would be one play
deciding the mix for every other."
  (let* ((held (context))
         (node ((oget held "createBufferSource")))
         (level ((oget held "createGain")))
         (asked (play-gain parsed))
         (x (play-x parsed))
         (y (play-y parsed))
         (z (play-z parsed)))
    (setf (oget node "buffer") (buffer-of url))
    (setf (oget (oget level "gain") "value")
          (* (entry-gain entry) (if (null asked) 1.0 asked)))
    ((oget node "connect") level)
    (if (or (null x) (null y) (null z))
        ((oget level "connect") (bus-node (entry-bus entry)))
        (let ((at (panner x y z)))
          ((oget level "connect") at)
          ((oget at "connect") (bus-node (entry-bus entry)))))
    ((oget node "start") 0)
    node))

(defun %shot (name entry parsed)
  "One one-shot, if the throttle lets this source have one. THE CLIP IS FOUND
BEFORE THE THROTTLE IS ASKED: a play that cannot sound must not spend the gap."
  (let ((url (pick-clip (entry-clips entry))))
    (cond ((null url) nil)
          ((null (buffer-of url)) (want-clip url) nil)
          ((allow-play name (play-source parsed) (now) (interval-of entry))
           (%sound-node entry parsed url))
          (t nil))))

(defun %stop-loop (bus)
  (let ((held (assoc bus *loops* :test #'string=)))
    (unless (null held)
      (handler-case ((oget (third held) "stop"))
        (error (e) (say (concatenate 'string "audio: stopping a loop: "
                                     (said e)))))
      (setf *loops* (remove bus *loops* :key #'car :test #'string=))))
  bus)

(defun %start-loop (bus entry url)
  (let* ((held (context))
         (node ((oget held "createBufferSource")))
         (level ((oget held "createGain"))))
    (setf (oget node "buffer") (buffer-of url)
          (oget node "loop") +true+)
    (setf (oget (oget level "gain") "value") (entry-gain entry))
    ((oget node "connect") level)
    ((oget level "connect") (bus-node bus))
    ((oget node "start") 0)
    (setf *loops* (cons (list bus url node)
                        (remove bus *loops* :key #'car :test #'string=)))
    node))

(defun %forget-want (bus)
  (setf *wanted* (remove bus *wanted* :key #'car :test #'string=)))

(defun %loop-sound (name entry)
  "Have this sound be what is looping on its bus, and do nothing if it already
is. The fix for lge's bug 4.

COMPARED BY URL AND NOT BY IDENTITY. lge holds the Audio element it started and
tests the next request against it with EQ, while APPLY-AUDIO builds a fresh
element for every zone naming a file -- so two zones sharing one piece of music
are two objects that are never EQ, and it restarts from the top every time a
player crosses between them. Compared here is the URL sounding against the URLs
this sound is made of. A loop whose clip has not decoded is remembered.

One per bus, which is right for music. An ambience bed is a non-positional
emitter instead -- keyed by id, so a game may crossfade two."
  (let* ((bus (entry-bus entry))
         (held (assoc bus *loops* :test #'string=)))
    (if (and held (member (second held) (entry-clips entry) :test #'string=))
        (progn (%forget-want bus) nil)
        (let ((url (pick-clip (entry-clips entry))))
          (cond ((null url) nil)
                ((null (buffer-of url))
                 (want-clip url)
                 (setf *wanted* (cons (cons bus name) (%forget-want bus)))
                 nil)
                (t (%stop-loop bus)
                   (%start-loop bus entry url)
                   (%forget-want bus)
                   t))))))

(defun accept-play (parsed)
  "Play what the server named, or say nothing is declared under that name. A
ONE-SHOT ASKS FOR ANOTHER CLIP AND A LOOP ASKS FOR A LOOP TO BE SOUNDING, which
is satisfied if it is. Which of the two a name is was declared with the sound."
  (let* ((name (play-name parsed))
         (entry (sound-entry name)))
    (cond ((null entry)
           (say (concatenate 'string "audio: no sound is declared as " name))
           nil)
          ((loops-p entry) (%loop-sound name entry))
          (t (%shot name entry parsed)))))

(defun bus-gain (name)
  (let ((node (cdr (assoc name *buses* :test #'string=))))
    (if (null node) nil (oget (oget node "gain") "value"))))

(defun set-bus (name share)
  "Set the bus called NAME to SHARE, a multiplier from zero upwards.

HEARD IMMEDIATELY BY EVERYTHING ALREADY PLAYING, which is lge's bug 2: a bus is
one GainNode every play is connected through, so there is nothing to reach into
and retune and nothing that can be missed. lge wrote the volume onto each cloned
element, and reached into three named channels by hand to half-fix it."
  (let ((node (cdr (assoc name *buses* :test #'string=))))
    (cond ((null node) nil)
          (t (setf (oget (oget node "gain") "value") share)
             name))))

(defun set-master (share)
  (cond ((null *master*) nil)
        (t (setf (oget (oget *master* "gain") "value") share)
           t)))

(defun accept-mix (parsed)
  "One bus's level, or the master's. What a volume slider reaches."
  (let ((bus (mix-bus parsed))
        (gain (mix-gain parsed)))
    (cond ((or (null bus) (null gain)) nil)
          ((string= bus "master") (set-master gain))
          (t (set-bus bus gain)))))

(defun stop-loops ()
  "Stop every looping sound: a game leaving a place with nothing to put on."
  (dolist (held *loops*)
    (%stop-loop (first held)))
  (setf *wanted* '())
  nil)

(on-decode :loops
           (lambda (url)
             (dolist (want *wanted*)
               (let ((entry (sound-entry (cdr want))))
                 (unless (null entry)
                   (when (member url (entry-clips entry) :test #'string=)
                     (%loop-sound (cdr want) entry)))))))
