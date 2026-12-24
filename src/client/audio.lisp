(defpackage #:lisp-graphics/client/audio
  (:use #:cl #:jscl/ffi)
  (:import-from #:lisp-graphics/client/js #:say #:aget #:alen #:+true+)
  (:import-from #:lisp-graphics/wire/frame #:absent-p)
  (:import-from #:lisp-graphics/wire/sound #:sounds-buses #:sounds-table
                #:play-name #:play-source #:play-gain
                #:play-x #:play-y #:play-z
                #:mix-bus #:mix-gain)
  (:import-from #:lisp-graphics/audio/throttle #:allow-play)
  (:import-from #:lisp-graphics/client/loading #:ask #:land #:drop)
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
per zone -- %LOOP-SOUND, comparing URLs.

THE MIXER ONLY. A noise standing somewhere is LISP-GRAPHICS/CLIENT/EMITTER and the room
it is heard in is LISP-GRAPHICS/CLIENT/SPACE; both are built out of what is exported
here.")
  (:export #:accept-sounds #:unlock-audio #:audio-context #:master
           #:*master* #:*buses*
           #:context #:clock #:ramp #:pin #:+least-fade+ #:said #:now
           #:bus-node #:sound-entry #:entry-bus #:entry-gain #:entry-clips
           #:interval-of #:loops-p
           #:buffer-of #:want-clip #:place #:panner #:send
           #:on-decode))
(in-package #:lisp-graphics/client/audio)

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

(defvar *send* nil
  "The one gain node every wet bus feeds and every convolver hangs off. One, so
a bus is connected once whatever spaces a game later declares.")

(defvar *on-decode* '()
  "Name to a function called with a URL as its clip finishes decoding. What
waits on a clip is an emitter or a room, both in files loaded after this one.")

(defun on-decode (name fn)
  (setf *on-decode* (cons (cons name fn)
                          (remove name *on-decode* :key #'car)))
  name)

(defvar *entry-at* (new #j:Object))
(defvar *buffer-at* (new #j:Object))

(defun sound-entry (name)
  (let ((found (oget *entry-at* name)))
    (if (eq found #j:undefined) nil found)))
(defun entry-bus (entry) (second entry))
(defun entry-gain (entry) (third entry))
(defun interval-of (entry) (fourth entry))
(defun loops-p (entry) (fifth entry))
(defun entry-clips (entry) (sixth entry))

(defun now () ((oget #j:performance "now")))

(defun said (e)
  (handler-case (princ-to-string e)
    (error () "something that will not print")))

(defun audio-context () *context*)

(defun master () *master*)

(defun %new-context ()
  "An AudioContext, or NIL and a line saying why there is not one. ABSENT-P and
not a handler: reading a global a browser does not define answers undefined, and
NEW on undefined is a TypeError, which is not a CL condition and is not caught."
  (if (absent-p #j:AudioContext)
      (progn (say "audio: this browser has no AudioContext") nil)
      (handler-case (new #j:AudioContext)
        (error (e) (say (concatenate 'string "audio: no context: " (said e)))
          nil))))

(defun context ()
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

(defun clock ()
  "The audio context's own clock, in seconds. Every automation time is measured
against this and never against performance.now, which is a different origin."
  (let ((held (context)))
    (if (null held) 0.0 (oget held "currentTime"))))

(defparameter +least-fade+ 0.005
  "The shortest ramp there is, in seconds. A ramp ending where it begins is a
jump, and a jump is a click.")

(defun ramp (param value seconds)
  "Take PARAM to VALUE over SECONDS, from wherever it is now.

A param with scheduled events ignores a write to .value, so every continuous
change in this client goes through here. Cancel, pin the current value, ramp."
  (let ((now (clock)))
    (handler-case
        (progn ((oget param "cancelScheduledValues") now)
               ((oget param "setValueAtTime") (oget param "value") now)
               ((oget param "linearRampToValueAtTime")
                value (+ now (max +least-fade+ seconds))))
      (error () (setf (oget param "value") value)))))

(defun pin (param value)
  "Put PARAM at VALUE now, cancelling whatever was scheduled. Cancel before the
write, because a write is ignored while events are scheduled; a write and not a
setValueAtTime, because RAMP reads .value back to find where to start."
  (handler-case ((oget param "cancelScheduledValues") (clock))
    (error () nil))
  (setf (oget param "value") value))

(defun %resumed (held)
  (handler-case
      (let ((work ((oget held "resume"))))
        (if (absent-p work)
            t
            ((oget work "then")
             (lambda (value)
               (declare (ignore value))
               (say "audio: the context is running"))
             (lambda (reason)
               (declare (ignore reason))
               (say "audio: the context refused to resume")))))
    (error (e) (say (concatenate 'string "audio: resume threw: " (said e))))))

(defun unlock-audio ()
  "Start the audio context, from inside a user gesture. The fix for lge's bug 1.

CALLED FROM A CLICK AND FROM NOWHERE ELSE. A browser will only run an
AudioContext from a handler the user caused, so this is reached from the pointer
handler in src/client/run.lisp and never from a frame. A no-op once the context
runs, so every click is as safe as the first. BOTH HALVES OF THE PROMISE: a
rejection is not a CL condition, so HANDLER-CASE takes the synchronous throw and
the second argument to THEN takes the rejection, as slynk.lisp:296-298 does."
  (let ((held (context)))
    (unless (null held)
      (when (string= "suspended" (clstring (oget held "state")))
        (%resumed held))))
  nil)

(defun %strings (array)
  (let ((out '()))
    (unless (absent-p array)
      (dotimes (i (alen array))
        (setf out (cons (clstring (aget array i)) out))))
    (reverse out)))

(defparameter +dry-buses+ '("music" "ambience")
  "Buses that do not feed the reverberation send.

MUSIC IS NOT IN THE ROOM: it is mixed, and a corridor's response over a finished
mix is a fault. AMBIENCE IS NOT IN IT EITHER, which is less obvious and was got
wrong first: a bed is a continuous drone, so its reverberation tail never decays
-- all a convolver does to it is smear it and double its energy, which is a wash
and not a room. What a room's response is FOR is transients. Footsteps and doors
and a voice ringing down forty metres of corridor are what tell you how big the
place is, and those are on SFX and VOICE.")

(defun send ()
  "The one node every wet bus feeds, made on first use. A game that declares no
space pays for a gain node with no consumers."
  (when (and (null *send*) (context))
    (setf *send* ((oget (context) "createGain"))))
  *send*)

(defun %ensure-buses (buses)
  "A gain node per declared bus, connected dry to the master and wet to the
send. Both: a room adds its tail to the direct sound rather than replacing it."
  (unless (absent-p buses)
    (dotimes (i (alen buses))
      (let ((name (clstring (aget buses i))))
        (when (null (assoc name *buses* :test #'string=))
          (let ((node ((oget (context) "createGain"))))
            ((oget node "connect") *master*)
            (unless (member name +dry-buses+ :test #'string=)
              ((oget node "connect") (send)))
            (setf *buses* (cons (cons name node) *buses*))))))))

(defun %hold-sound (raw)
  (let* ((name (clstring (oget raw "name")))
         (entry (list name
                      (clstring (oget raw "bus"))
                      (oget raw "gain")
                      (oget raw "interval")
                      (not (absent-p (oget raw "loops")))
                      (%strings (oget raw "clips")))))
    (setf *table* (cons entry *table*)
          (oget *entry-at* name) entry)
    name))

(defun %lost (url why)
  "Say this clip is not coming.

IT SAYS NOTHING TO LISP-GRAPHICS/CLIENT/LOADING AND THAT IS DELIBERATE. There are four
ways to lose a clip and only two of them are the bytes not arriving; the other
two -- no context, and decodeAudioData refusing what it was handed -- happen with
the octets in hand and already counted. Counting them here as well would take a
loading screen past its own total. %FETCH is the one place that knows which of
the four this is, so %FETCH is the one place that counts."
  (setf *pending* (remove url *pending* :test #'string=))
  (say (concatenate 'string "audio: " url " " why)))

(defun %decoded (url buffer)
  "Hold the decoded clip, and start whatever was waiting on these bytes.

Anything may have asked before the bytes could arrive: a bus waiting for music
is *WANTED*, and emitters and spaces wait on *ON-DECODE*. A game declares those
in SETUP, so not one of them can start on arrival."
  (setf *pending* (remove url *pending* :test #'string=)
        *buffers* (cons (cons url buffer)
                        (remove url *buffers* :key #'car :test #'string=))
        (oget *buffer-at* url) buffer)
  (dolist (hook (copy-list *on-decode*))
    (handler-case (funcall (cdr hook) url)
      (error (e) (say (concatenate 'string "audio: waiting on " url ": "
                                   (said e))))))
  url)

(defun %decode (url bytes)
  (let ((held (context)))
    (if (null held)
        (%lost url "arrived with no audio context to decode it")
        (handler-case
            (let ((work ((oget held "decodeAudioData") bytes)))
              (if (absent-p work)
                  (%lost url "was not decoded and nothing said why")
                  ((oget work "then")
                   (lambda (buffer) (%decoded url buffer))
                   (lambda (reason)
                     (declare (ignore reason))
                     (%lost url "could not be decoded")))))
          (error (e) (%lost url (said e)))))))

(defun %fetch (url)
  "Ask for a clip's octets and decode them once they are here.

TWO PROMISES AND FOUR WAYS TO FAIL, none of which is a CL condition: the fetch
may reject, the body may not read as an ArrayBuffer, decodeAudioData may reject
on what is not audio, and any call may throw. All four end in a readable line."
  (handler-case
      (let ((asking ((oget (#j:fetch (jsstring url)) "then")
                     (lambda (response) ((oget response "arrayBuffer"))))))
        ((oget asking "then")
         (lambda (bytes)
           (land (oget bytes "byteLength"))
           (%decode url bytes))
         (lambda (reason)
           (declare (ignore reason))
           (drop)
           (%lost url "could not be fetched"))))
    (error (e) (drop) (%lost url (said e)))))

(defun want-clip (url)
  "Fetch URL unless it is held or already on its way."
  (when (and (null (buffer-of url))
             (null (member url *pending* :test #'string=)))
    (setf *pending* (cons url *pending*))
    (ask)
    (%fetch url))
  url)

(defun buffer-of (url)
  (let ((found (oget *buffer-at* url)))
    (if (eq found #j:undefined) nil found)))

(defun accept-sounds (parsed)
  "Take the whole declared sound table, and start fetching every clip in it.

FETCHED HERE AND NOT AT THE FIRST PLAY: a footstep that begins a round trip when
the foot lands is heard after it landed. Bytes come over HTTP and never off this
socket -- what arrived here is names, buses, gains, intervals and URLs."
  (let ((held (context)))
    (unless (null held)
      (%ensure-buses (sounds-buses parsed))))
  (setf *table* '()
        *entry-at* (new #j:Object))
  (let ((table (sounds-table parsed)))
    (unless (absent-p table)
      (dotimes (i (alen table))
        (%hold-sound (aget table i)))))
  (dolist (entry *table*)
    (dolist (url (entry-clips entry))
      (want-clip url)))
  (length *table*))

(defun bus-node (name)
  (let ((held (cdr (assoc name *buses* :test #'string=))))
    (if (null held) *master* held)))

(defun place (node x y z)
  "Put NODE where the world says it is. positionX is an AudioParam, setPosition
is the older call, and a PannerNode and the AudioListener take both alike."
  (if (absent-p (oget node "positionX"))
      ((oget node "setPosition") x y z)
      (setf (oget (oget node "positionX") "value") x
            (oget (oget node "positionY") "value") y
            (oget (oget node "positionZ") "value") z)))

(defun panner (x y z)
  (let ((node ((oget (context) "createPanner"))))
    (setf (oget node "panningModel") (jsstring "HRTF")
          (oget node "distanceModel") (jsstring "inverse")
          (oget node "refDistance") 1
          (oget node "maxDistance") 10000
          (oget node "rolloffFactor") 1)
    (place node x y z)
    node))

