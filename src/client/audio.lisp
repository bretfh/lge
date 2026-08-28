(defpackage #:lge2/client/audio
  (:use #:cl #:jscl/ffi)
  (:import-from #:lge2/client/js #:say #:aget #:alen #:+true+)
  (:import-from #:lge2/wire/frame #:absent-p)
  (:import-from #:lge2/wire/sound #:sounds-buses #:sounds-table
                #:play-name #:play-source #:play-gain
                #:play-x #:play-y #:play-z)
  (:import-from #:lge2/wire/view #:view-eye)
  (:import-from #:lge2/audio/throttle #:allow-play)
  (:documentation "Sound on the page: one AudioContext, a gain node per bus, a
decoded buffer per clip, and a source node per play.

WEBAUDIO AND NOT <audio> ELEMENTS. lge is built out of Audio elements and
cloneNode, and three of the four bugs below are that choice and not mistakes on
top of it: an element carries its own volume, so a mix is fixed at the moment a
clip starts; it is a decode per play; and it has no position at any price.

THERE IS NO DEFCLASS AND NO DEFSTRUCT HERE, as there is nowhere in this client:
a registry is an alist rebuilt on write and a handle is a plain JS object. There
is no evidence JSCL's accessors work and this will not be the file to find out.

FOUR THINGS LGE GOT WRONG, EACH FIXED IN A NAMED PLACE. 1. AUTOPLAY: it primes
nothing on a gesture, resumes nothing, and starts music from a frame that
arrives before any click, so it silently does not play -- UNLOCK-AUDIO, called
from run.lisp's pointer handler. 2. VOLUME NEVER REACHING A PLAYING SOUND,
because audio.lisp:86-103 writes it onto the clone it just made -- SET-BUS, over
a GainNode every play is connected through. 3. A THROTTLE GLOBAL TO THE NAME
THAT STOPS RATHER THAN SKIPS, audio.lisp:36-39 -- src/audio/throttle.lisp, which
answers a yes or a no, and a no makes no node. 4. A LOOP RESTARTING ON ITSELF,
because lge compares Audio elements with EQ while APPLY-AUDIO builds a fresh one
per zone -- %LOOP-SOUND, comparing URLs.")
  (:export #:accept-sounds #:accept-play #:accept-eye #:unlock-audio
           #:set-bus #:set-master #:bus-gain #:stop-loops #:audio-context))
(in-package #:lge2/client/audio)

(defvar *context* nil)
(defvar *master* nil)

(defvar *buses* '()
  "Bus name to GainNode, made once and never remade: a resend of the table must
not put the mix back to where the player found it.")

(defvar *table* '()
  "Sound name to (name bus gain interval loops clips), clips being URL strings.")

(defvar *buffers* '()
  "Clip URL to decoded AudioBuffer: one decode per clip and not one per play.")

(defvar *pending* '()
  "Clip URLs being fetched or decoded, so nothing asks twice.")

(defvar *loops* '()
  "Bus name to (bus url node). The URL is what a repeat request is compared
against; holding the node alone is lge's bug 4.")

(defvar *wanted* '()
  "Bus name to the sound name a loop was asked for before its clip had decoded.
Without this the request is lost and the music never starts, which is bug 1's
symptom and not bug 1.")

(defun %entry (name) (assoc name *table* :test #'string=))
(defun %bus-of (entry) (second entry))
(defun %gain-of (entry) (third entry))
(defun %interval-of (entry) (fourth entry))
(defun %loops-p (entry) (fifth entry))
(defun %clips-of (entry) (sixth entry))

(defun %now () ((oget #j:performance "now")))

(defun %said (e)
  (handler-case (princ-to-string e)
    (error () "something that will not print")))

(defun audio-context () *context*)

(defun %new-context ()
  "An AudioContext, or NIL and a line saying why there is not one. ABSENT-P and
not a handler: reading a global a browser does not define answers undefined, and
NEW on undefined is a TypeError, which is not a CL condition and is not caught."
  (if (absent-p #j:AudioContext)
      (progn (say "audio: this browser has no AudioContext") nil)
      (handler-case (new #j:AudioContext)
        (error (e) (say (concatenate 'string "audio: no context: " (%said e)))
          nil))))

(defun %context ()
  "The one AudioContext, made on first use, with the master gain behind it. It
is made suspended, before any click, and that is not the autoplay bug: a
suspended context decodes, holds buffers and connects perfectly well."
  (when (null *context*)
    (let ((made (%new-context)))
      (unless (null made)
        (setf *context* made
              *master* ((oget made "createGain")))
        ((oget *master* "connect") (oget made "destination")))))
  *context*)

(defun %resumed (context)
  (handler-case
      (let ((work ((oget context "resume"))))
        (if (absent-p work)
            t
            ((oget work "then")
             (lambda (value)
               (declare (ignore value))
               (say "audio: the context is running"))
             (lambda (reason)
               (declare (ignore reason))
               (say "audio: the context refused to resume")))))
    (error (e) (say (concatenate 'string "audio: resume threw: " (%said e))))))

(defun unlock-audio ()
  "Start the audio context, from inside a user gesture. The fix for lge's bug 1.

CALLED FROM A CLICK AND FROM NOWHERE ELSE. A browser will only run an
AudioContext from a handler the user caused, so this is reached from the pointer
handler in src/client/run.lisp and never from a frame. A no-op once the context
runs, so every click is as safe as the first. BOTH HALVES OF THE PROMISE: a
rejection is not a CL condition, so HANDLER-CASE takes the synchronous throw and
the second argument to THEN takes the rejection, as slynk.lisp:296-298 does."
  (let ((context (%context)))
    (unless (null context)
      (when (string= "suspended" (clstring (oget context "state")))
        (%resumed context))))
  nil)

(defun %strings (array)
  (let ((out '()))
    (unless (absent-p array)
      (dotimes (i (alen array))
        (setf out (cons (clstring (aget array i)) out))))
    (reverse out)))

(defun %ensure-buses (buses)
  (unless (absent-p buses)
    (dotimes (i (alen buses))
      (let ((name (clstring (aget buses i))))
        (when (null (assoc name *buses* :test #'string=))
          (let ((node ((oget (%context) "createGain"))))
            ((oget node "connect") *master*)
            (setf *buses* (cons (cons name node) *buses*))))))))

(defun %hold-sound (raw)
  (let ((name (clstring (oget raw "name"))))
    (setf *table*
          (cons (list name
                      (clstring (oget raw "bus"))
                      (oget raw "gain")
                      (oget raw "interval")
                      (not (absent-p (oget raw "loops")))
                      (%strings (oget raw "clips")))
                (remove name *table* :key #'car :test #'string=)))
    name))

(defun %lost (url why)
  (setf *pending* (remove url *pending* :test #'string=))
  (say (concatenate 'string "audio: " url " " why)))

(defun %decoded (url buffer)
  (setf *pending* (remove url *pending* :test #'string=)
        *buffers* (cons (cons url buffer)
                        (remove url *buffers* :key #'car :test #'string=)))
  (dolist (want *wanted*)
    (let ((entry (%entry (cdr want))))
      (unless (null entry)
        (when (member url (%clips-of entry) :test #'string=)
          (%loop-sound (cdr want) entry)))))
  url)

(defun %decode (url bytes)
  (let ((context (%context)))
    (if (null context)
        (%lost url "arrived with no audio context to decode it")
        (handler-case
            (let ((work ((oget context "decodeAudioData") bytes)))
              (if (absent-p work)
                  (%lost url "was not decoded and nothing said why")
                  ((oget work "then")
                   (lambda (buffer) (%decoded url buffer))
                   (lambda (reason)
                     (declare (ignore reason))
                     (%lost url "could not be decoded")))))
          (error (e) (%lost url (%said e)))))))

(defun %fetch (url)
  "Ask for a clip's octets and decode them once they are here.

TWO PROMISES AND FOUR WAYS TO FAIL, none of which is a CL condition: the fetch
may reject, the body may not read as an ArrayBuffer, decodeAudioData may reject
on what is not audio, and any call may throw. All four end in a readable line."
  (handler-case
      (let ((asking ((oget (#j:fetch (jsstring url)) "then")
                     (lambda (response) ((oget response "arrayBuffer"))))))
        ((oget asking "then")
         (lambda (bytes) (%decode url bytes))
         (lambda (reason)
           (declare (ignore reason))
           (%lost url "could not be fetched"))))
    (error (e) (%lost url (%said e)))))

(defun %want (url)
  (when (and (null (assoc url *buffers* :test #'string=))
             (null (member url *pending* :test #'string=)))
    (setf *pending* (cons url *pending*))
    (%fetch url))
  url)

(defun accept-sounds (parsed)
  "Take the whole declared sound table, and start fetching every clip in it.

FETCHED HERE AND NOT AT THE FIRST PLAY: a footstep that begins a round trip when
the foot lands is heard after it landed. Bytes come over HTTP and never off this
socket -- what arrived here is names, buses, gains, intervals and URLs."
  (let ((context (%context)))
    (unless (null context)
      (%ensure-buses (sounds-buses parsed))))
  (setf *table* '())
  (let ((table (sounds-table parsed)))
    (unless (absent-p table)
      (dotimes (i (alen table))
        (%hold-sound (aget table i)))))
  (dolist (entry *table*)
    (dolist (url (%clips-of entry))
      (%want url)))
  (length *table*))

(defun %bus-node (name)
  (let ((held (cdr (assoc name *buses* :test #'string=))))
    (if (null held) *master* held)))

(defun %place (node x y z)
  "Put NODE where the world says it is. positionX is an AudioParam, setPosition
is the older call, and a PannerNode and the AudioListener take both alike."
  (if (absent-p (oget node "positionX"))
      ((oget node "setPosition") x y z)
      (setf (oget (oget node "positionX") "value") x
            (oget (oget node "positionY") "value") y
            (oget (oget node "positionZ") "value") z)))

(defun %panner (x y z)
  (let ((panner ((oget (%context) "createPanner"))))
    (setf (oget panner "panningModel") (jsstring "HRTF")
          (oget panner "distanceModel") (jsstring "inverse")
          (oget panner "refDistance") 1
          (oget panner "maxDistance") 10000
          (oget panner "rolloffFactor") 1)
    (%place panner x y z)
    panner))

(defun accept-eye (parsed)
  "Move the listener to where the view frame says the eye is. Nothing happens
before there is a context: making one here is making it far from any gesture."
  (unless (null *context*)
    (let ((eye (view-eye parsed)))
      (unless (absent-p eye)
        (when (>= (alen eye) 3)
          (%place (oget *context* "listener")
                  (aget eye 0) (aget eye 1) (aget eye 2))))))
  nil)

(defun %pick (urls)
  "One of URLS at random: the cheap variation lge is right about. MIN and not
trust, because an index off the end is NTH answering NIL, a silent play."
  (if (null urls)
      nil
      (nth (min (- (length urls) 1)
                (floor (* (#j:Math:random) (length urls))))
           urls)))

(defun %held (url)
  (cdr (assoc url *buffers* :test #'string=)))

(defun %sound-node (entry parsed url)
  "One play: SOURCE, GAIN, PANNER, BUS, MASTER.

The per-play gain is the declared gain times what the frame asked for, and it is
a node of its own: the bus is shared and live, which is what makes SET-BUS reach
a sound already playing, and a per-play level written into it would be one play
deciding the mix for every other."
  (let* ((context (%context))
         (node ((oget context "createBufferSource")))
         (level ((oget context "createGain")))
         (asked (play-gain parsed))
         (x (play-x parsed))
         (y (play-y parsed))
         (z (play-z parsed)))
    (setf (oget node "buffer") (%held url))
    (setf (oget (oget level "gain") "value")
          (* (%gain-of entry) (if (null asked) 1.0 asked)))
    ((oget node "connect") level)
    (if (or (null x) (null y) (null z))
        ((oget level "connect") (%bus-node (%bus-of entry)))
        (let ((panner (%panner x y z)))
          ((oget level "connect") panner)
          ((oget panner "connect") (%bus-node (%bus-of entry)))))
    ((oget node "start") 0)
    node))

(defun %shot (name entry parsed)
  "One one-shot, if the throttle lets this source have one. THE CLIP IS FOUND
BEFORE THE THROTTLE IS ASKED: a play that cannot sound must not spend the gap."
  (let ((url (%pick (%clips-of entry))))
    (cond ((null url) nil)
          ((null (%held url)) (%want url) nil)
          ((allow-play name (play-source parsed) (%now) (%interval-of entry))
           (%sound-node entry parsed url))
          (t nil))))

(defun %stop-loop (bus)
  (let ((held (assoc bus *loops* :test #'string=)))
    (unless (null held)
      (handler-case ((oget (third held) "stop"))
        (error (e) (say (concatenate 'string "audio: stopping a loop: "
                                     (%said e)))))
      (setf *loops* (remove bus *loops* :key #'car :test #'string=))))
  bus)

(defun %start-loop (bus entry url)
  (let* ((context (%context))
         (node ((oget context "createBufferSource")))
         (level ((oget context "createGain"))))
    (setf (oget node "buffer") (%held url)
          (oget node "loop") +true+)
    (setf (oget (oget level "gain") "value") (%gain-of entry))
    ((oget node "connect") level)
    ((oget level "connect") (%bus-node bus))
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
this sound is made of. A loop whose clip has not decoded is remembered."
  (let* ((bus (%bus-of entry))
         (held (assoc bus *loops* :test #'string=)))
    (if (and held (member (second held) (%clips-of entry) :test #'string=))
        (progn (%forget-want bus) nil)
        (let ((url (%pick (%clips-of entry))))
          (cond ((null url) nil)
                ((null (%held url))
                 (%want url)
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
         (entry (%entry name)))
    (cond ((null entry)
           (say (concatenate 'string "audio: no sound is declared as " name))
           nil)
          ((%loops-p entry) (%loop-sound name entry))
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

(defun stop-loops ()
  "Stop every looping sound: a game leaving a place with nothing to put on."
  (dolist (held *loops*)
    (%stop-loop (first held)))
  (setf *wanted* '())
  nil)
