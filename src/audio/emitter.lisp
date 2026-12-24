(defpackage #:lisp-graphics/audio/emitter
  (:use #:cl)
  (:local-nicknames (#:d #:lisp-graphics/data)
                    (#:sound #:lisp-graphics/audio/sound)
                    (#:wire #:lisp-graphics/wire/sound))
  (:documentation "Something in the world that is making a noise, held by name so
it can be moved, muffled and stopped.

A SOUND IS A RECORDING AND AN EMITTER IS A THING MAKING ONE. LISP-GRAPHICS/AUDIO/SOUND
declares what can be heard -- clips, a bus, a gain, an interval, whether it
loops -- and holds no position, because a recording has none. This file is the
other half: a named instance of one of those, standing somewhere, which begins,
persists, moves and ends. A game with a buzzing light in every corridor declares
ONE sound and forty emitters.

WITHOUT IT A LOOP WAS ONE PER BUS. That is what the client shipped with:
LISP-GRAPHICS/CLIENT/AUDIO kept looping sources in an alist keyed by BUS and connected
them straight to the bus node, so there could be one ambience at a time, it
could not be placed, and asking for a second replaced the first. That is enough
for music and it is not what a 3D engine owes a game. Positional loops are the
ordinary case -- a generator, a pipe, a fire, a fluorescent tube -- and they are
the case that was missing.

AN EMITTER IS A DECLARATION AND IT RESENDS ITSELF, which is the whole spine of
this engine and the reason this file exists at all rather than a game calling
BROADCAST with an EMIT frame. A game that starts a hum and then has a player
reload the page would otherwise have a silent building: the client that comes
back has never heard of the hum, and nothing would tell it. Held here, an
emitter is in LISP-GRAPHICS/GAME/SERVE's DECLARED list beside the meshes and the sound
table, and a joining client is told about every noise already sounding.

THE ENGINE DOES NOT COMPUTE OCCLUSION AND WILL NOT. It is a question about what
is between two points, this engine has no geometry, and LGE's position on that
is already written down in horror-v2's own system definition: \"lisp-graphics has no
collision and says so: a body is the game's business.\" So OCCLUSION is a number
a game writes, nought for a clear line and one for a wall, and what the engine
owes back is that the number means something specific and the same every time.
See LISP-GRAPHICS/CLIENT/AUDIO:%OCCLUDE.

MOVING ONE IS SETTING IT AGAIN. There is no MOVE verb and no MUFFLE verb: EMIT
takes the whole state, the way every other declaration in this tree does, and
LISP-GRAPHICS/SERVE/ECHO makes an unchanged one cost a string comparison. A game that
updates forty emitters every tick and moves none of them puts nothing on the
wire.

AN EMITTER WITH NO POSITION IS A BED, and it is the case the loops alist could
not express. LISP-GRAPHICS/CLIENT/AUDIO keys non-positional loops by BUS: there is one at
a time and asking for a second replaces the first, which is right for music --
a game has one piece playing -- and wrong for ambience, which is the two things
that have to CROSSFADE. An indoor room tone against an outdoor wind is two beds
and one bus, and under the old arrangement the second silenced the first. Held
here under an id like every other emitter, a game has as many as it has places
to be, each with its own gain, and crossing a threshold is two gains moving
rather than one sound being replaced by another.

AN EMITTER MAY BE ONE CLIENT'S. What a player hears is decided at their own ear
-- which fitting is overhead, how much wall is between -- and two players in one
building hear two different things. An emitter with an OWNER is greeted to and
hushed for that client alone; the rest are the world's and everybody's. NAMED,
SILENCE, HUSH and FRAMES take the owner as their last argument.

A BED IS NOT MERELY AN EMITTER STANDING ON YOUR HEAD. It skips the panner
entirely, which is what makes it a bed: an HRTF panner at the listener's own
position is a direction the ear cannot resolve and an inverse-distance curve
dividing by nearly nothing, so a diffuse noise placed at the ear is a loud noise
smeared somewhere specific. What a room tone should have is no direction at all.")
  (:export #:emitter #:emitterp #:emit #:emitters #:named #:silence #:hush
           #:forget-owner
           #:id-of #:owner-of #:sound-of #:x-of #:y-of #:z-of #:placedp
           #:gain-of #:ref-of #:rolloff-of #:occlusion-of
           #:detune-of #:fade-of
           #:frames #:frame-of))
(in-package #:lisp-graphics/audio/emitter)

(defvar *emitters* (d:table))

(defclass emitter ()
  ((id :initarg :id :reader id-of)
   (owner :initarg :owner :reader owner-of :initform nil)
   (sound :initarg :sound :reader sound-of)
   (x :initarg :x :reader x-of)
   (y :initarg :y :reader y-of)
   (z :initarg :z :reader z-of)
   (gain :initarg :gain :reader gain-of)
   (ref :initarg :ref :reader ref-of)
   (rolloff :initarg :rolloff :reader rolloff-of)
   (occlusion :initarg :occlusion :reader occlusion-of)
   (detune :initarg :detune :reader detune-of)
   (fade :initarg :fade :reader fade-of))
  (:documentation "One noise, standing somewhere -- or nowhere, which is a bed."))

(defun emitterp (x) (typep x 'emitter))

(defun placedp (e)
  "Whether this emitter is somewhere. A bed is not, and the client gives it no
panner."
  (and (x-of e) (y-of e) (z-of e) t))

(defmethod print-object ((e emitter) stream)
  (print-unreadable-object (e stream :type t)
    (if (placedp e)
        (format stream "~a ~a at ~,1f ~,1f ~,1f~@[ occluded ~,2f~]"
                (id-of e) (sound-of e) (x-of e) (y-of e) (z-of e)
                (and (plusp (occlusion-of e)) (occlusion-of e)))
        (format stream "~a ~a everywhere at ~,2f"
                (id-of e) (sound-of e) (gain-of e)))))

(defun %key (owner id)
  (if owner (format nil "~a@~a" owner id) id))

(defun named (id &optional owner) (d:at (d:all *emitters*) (%key owner id)))

(defun emitters (&optional (owner nil ownerp))
  "Every emitter, in id order; or, given an owner, the world's and that
client's own."
  (sort (if ownerp
            (remove-if-not (lambda (e) (or (null (owner-of e))
                                           (equal owner (owner-of e))))
                           (d:vals (d:all *emitters*)))
            (d:vals (d:all *emitters*)))
        #'string< :key #'id-of))

(defparameter +ref+ 1.0
  "Metres within which an emitter is at full level.

ONE, BECAUSE THE INVERSE DISTANCE MODEL DIVIDES BY IT. WebAudio's inverse model
is ref / (ref + rolloff * (d - ref)), so a reference distance of one metre and a
rolloff of one is the textbook 1/d falloff and everything else is measured
against that. A game with a big quiet thing -- a generator hall, a river --
raises this rather than the gain: gain makes it louder everywhere and ref makes
it audible further away without being deafening up close.")

(defparameter +rolloff+ 1.0
  "How fast it falls off past REF. Higher is more local.")

(defparameter +fade+ 0.25
  "Seconds a starting emitter takes to reach its gain, and a stopping one to
leave it.

NOT ZERO, WHICH IS WHAT THIS SHIPPED WITH. %EMIT-START began a source at full
gain and %EMIT-STOP called stop(), so a game changing which of two fittings is
the near one heard a click going out and a click coming in. A quarter of a
second is under a footstep and over the few milliseconds a discontinuity needs
to be audible as one.")

(defun emit (id sound &key (x nil) (y nil) (z nil) (gain 1.0)
                        (ref +ref+) (rolloff +rolloff+) (occlusion 0.0)
                        (detune 0.0) (fade +fade+) owner)
  "Declare that SOUND is being made at X Y Z, under the name ID.

IDEMPOTENT AND WHOLE. Calling it again with the same id moves and retunes the
emitter that is already there rather than starting a second copy -- an emitter
is a state and this is that state, complete. That is what makes it safe to call
from a tick for every noise in the world, every tick, and let the echo decide
what is worth sending.

ALL THREE COORDINATES OR NONE. None is a BED: a noise with no position, which
skips the panner and is heard at its gain wherever the listener stands. Two of
the three is refused rather than completed, because the coordinate that would be
invented is zero and zero is a real place -- LISP-GRAPHICS/AUDIO/SOUND:PLAY-FRAME refuses
it for the same reason and in the same words.

DETUNE IS CENTS AND IT IS WHAT KEEPS ONE CLIP FROM BEING ONE LOUD SOUND. N
copies of an identical waveform at an identical frequency do not sound like N
things; they sum into one thing N times as loud. A game with forty ballasts
either ships forty clips or hands each emitter a few cents of its own, and the
second is two lines on a node this engine already makes.

REFUSES A SOUND NOBODY DECLARED, by name, here, rather than sending a frame the
client will look up and drop with a line in a console nobody is reading. It is
the same check LISP-GRAPHICS/AUDIO/SOUND makes about buses and for the same reason: each
of these is a way to be quietly inaudible."
  (unless (sound:named sound)
    (error "no sound is declared as ~s, so nothing can be emitting it; ~
            there is ~{~a~^ ~}"
           sound (mapcar #'sound:name (sound:sounds))))
  (unless (or (and (null x) (null y) (null z))
              (and x y z))
    (error "the emitter ~s was given ~s ~s ~s as a position; it is all three or ~
            none, and the missing one would have to be invented as zero, which ~
            is a real place in the world. None of the three is a bed: a noise ~
            with no position, heard wherever the listener is"
           id x y z))
  (unless (plusp ref)
    (error "the emitter ~s has a reference distance of ~a, and the inverse ~
            distance model divides by it" id ref))
  (let ((e (make-instance 'emitter :id id :owner owner :sound sound
                                   :x (and x (float x 1.0))
                                   :y (and y (float y 1.0))
                                   :z (and z (float z 1.0))
                                   :gain (float gain 1.0)
                                   :ref (float ref 1.0)
                                   :rolloff (float rolloff 1.0)
                                   :occlusion (float occlusion 1.0)
                                   :detune (float detune 1.0)
                                   :fade (float fade 1.0))))
    (d:keep! *emitters* (%key owner id) e)
    id))

(defun frame-of (e)
  (wire:emit :id (id-of e) :name (sound-of e) :stop nil
             :x (x-of e) :y (y-of e) :z (z-of e)
             :gain (gain-of e) :ref (ref-of e) :rolloff (rolloff-of e)
             :occlusion (occlusion-of e)
             :detune (detune-of e) :fade (fade-of e)))

(defun silence (id &optional owner)
  "Stop the emitter called ID and tell every client to.

THE FRAME IS ANSWERED AND NOT SENT, because this file holds no socket. A caller
that wants it broadcast broadcasts it; LISP-GRAPHICS/GAME/SERVE does it for the ordinary
case. Answers NIL for an id nobody emitted, which is not an error -- a game
silencing whatever it has is entitled to not know.

AND IT CARRIES THE FADE IT WAS EMITTED WITH, so a stop is the other half of the
start rather than a cut.

BROADCAST IT UNDER WIRE:EMIT-KEY AND NOT UNKEYED. A stop lands in the same slot
on the client that the start landed in, so it is the same key -- and sending it
without one leaves LISP-GRAPHICS/SERVE/ECHO believing that slot still holds the start.
The next start is then byte-identical to what it thinks is already there and is
suppressed, and the emitter never comes back. It is the rule ECHO's docstring
states -- the key is the slot the frame lands in -- and it is easy to break here
because a stop frame looks like a different kind of thing and is not."
  (let ((held (named id owner)))
    (when held
      (d:drop! *emitters* (%key owner id))
      (wire:emit :id id :stop t :fade (fade-of held)))))

(defun hush (&optional (owner nil ownerp))
  "Stop every emitter, or every emitter OWNER has, and answer (KEY . FRAME)
pairs that say so.

PAIRED, LIKE FRAMES, so a caller cannot broadcast a stop without the key it has
to go under. Answering bare frames is what this did, and every caller then
dropped them onto the socket unkeyed -- see SILENCE for what that costs."
  (loop :for e :in (if ownerp
                       (remove-if-not (lambda (e) (equal owner (owner-of e)))
                                      (emitters))
                       (emitters))
        :for frame := (silence (id-of e) (owner-of e))
        :when frame :collect (cons (wire:emit-key (id-of e)) frame)))

(defun forget-owner (owner)
  "Drop every emitter OWNER has, saying nothing: the client it was for has gone."
  (dolist (e (emitters))
    (when (equal owner (owner-of e))
      (d:drop! *emitters* (%key owner (id-of e)))))
  nil)

(defun frames (&optional (owner nil ownerp))
  "Every emitter as a frame under the key it lands in, for the greeting: the
world's, or the world's and OWNER's own.

Answers NIL when nothing is emitting, so a game with no positional audio pays
one NIL for having none."
  (loop :for e :in (if ownerp
                       (emitters owner)
                       (remove-if #'owner-of (emitters)))
        :collect (cons (wire:emit-key (id-of e)) (frame-of e))))
