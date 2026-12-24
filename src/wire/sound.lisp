(defpackage #:lisp-graphics/wire/sound
  (:use #:cl #:lisp-graphics/wire/frame)
  (:documentation "Every sound there is, by name, and the word that plays one.

NAMES GO ON THIS WIRE AND CLIP BYTES NEVER DO. lge got this right and it is the
one part of its audio worth copying wholesale: src/server.lisp:125 sends the
whole sound table once, as names and paths, and :163-171 serves the .ogg over
plain HTTP. A sound is a few dozen bytes of declaration and a clip is a hundred
kilobytes of Vorbis; putting the second through a socket that has no chunking
and no backpressure would occupy the handler thread for the length of the send
and hand the browser one message it must hold entire before parsing any of it.
Over HTTP the browser gets ranges, caching and a progress bar it already knows
how to draw, for nothing. CLIPS is therefore a vector of URL strings and this
file could not carry octets if it wanted to.

ONE NAME HOLDS SEVERAL CLIPS AND THE CLIENT PICKS ONE. Also lge's, from
audio-defs.lisp:3-6, and also right: five recordings of a footstep cost five
files and give variation that no amount of pitch shifting at play time will,
because what varies between two real footsteps is not pitch. The choice is the
client's because the server has no reason to care which one was heard and
sending an index would make a play frame carry a decision instead of a request.

THE TABLE IS ONE FRAME AND NOT ONE FRAME PER SOUND. A game has tens of sounds
and the whole table is smaller than a single mip level, so there is nothing to
save by sending them apart, and a client that holds half a table has no way to
know that is what it holds. The graph frame is the same shape for the same
reason.

INTERVAL TRAVELS WITH THE SOUND AND NOT WITH THE PLAY. A caller cannot get a
throttle wrong that it never passes. lge's note on audio-defs.lisp:8-10 says
exactly this and it is the reason the field is here.

A PLAY CARRIES A SOURCE. This is the field lge did not have and the reason its
throttle silenced the second of two monsters swinging at once: without knowing
who asked, a minimum interval can only be global to the name. SOURCE is a
string, opaque here, and an absent one is its own throttle rather than a
wildcard. POSITION AND GAIN ARE OPTIONAL, absent meaning respectively that the
sound is not in the world and that the declared gain stands.

AN EMIT IS A THING THAT IS MAKING A NOISE, AND A PLAY IS A NOISE THAT HAPPENED.
That is the whole difference and it is why there are two frames rather than one
with a flag. A play is an event: it has no identity, two identical ones are two
sounds, and it is over. An emit is a STATE -- a ballast buzzing in a corridor, a
pipe dripping, a generator two rooms away -- which begins, persists, moves, is
attenuated by distance and by what is in the way, and ends. Everything that
follows from that distinction is in the fields: an emit is keyed by an ID, so a
second frame for the same one moves it rather than starting a second copy; it
carries the distance model it wants; and it can say STOP.

WITHOUT IT A LOOP IS ONE PER BUS AND HAS NO POSITION. That is what this engine
shipped with and it is only enough for music: LISP-GRAPHICS/CLIENT/AUDIO held loops in an
alist keyed by bus and connected them straight to the bus node, so two buzzing
lights were impossible to express and a buzzing light was impossible to place. A
positional loop is not a horror game's special requirement; it is what a 3D
audio engine is for.

OCCLUSION IS A NUMBER THE GAME SENDS AND THE ENGINE NEVER COMPUTES. Nought is a
clear line to the ear and one is a wall in the way. It has to be the game's
because it is a question about geometry, and this engine has none -- the same
reason LGE has no collision and says so. What the engine owes in return is that
the number does something specific and documented: it takes the top off the
sound and pulls the level down, which is what a wall does to noise on the other
side of it. See LISP-GRAPHICS/CLIENT/AUDIO:%OCCLUDE for the curve.

REF AND ROLLOFF TRAVEL WITH THE EMITTER AND NOT WITH THE SOUND, unlike GAIN and
INTERVAL, which are properties of the recording. How far a noise carries is a
property of the noise's PLACE: the same buzz is audible across a courtyard and
inaudible through a doorway, and the declaration cannot know which of the two
this instance is.

AN EMITTER WITH NO POSITION IS A BED, all three coordinates or none, the rule
PLAY already has. The client's non-positional loops are keyed by bus, so there
is one at a time; a bed is keyed by id, which is what lets an indoor room tone
and an outdoor wind crossfade.

DETUNE IS CENTS, so one clip can be many fittings: identical waveforms at
identical frequencies sum into one loud tone rather than sounding like several.

FADE IS SECONDS AND IT IS BOTH ENDS. A game can ramp by re-emitting every tick,
which is a frame per tick per ramp and a ramp quantised to the tick rate.")
  (:export #:sounds #:sounds-buses #:sounds-table
           #:play #:play-clip #:play-name #:play-source #:play-gain
           #:play-x #:play-y #:play-z #:+sounds-key+
           #:emit #:emit-clip #:emit-offset #:emit-id #:emit-name #:emit-stop
           #:emit-x #:emit-y #:emit-z
           #:emit-gain #:emit-ref #:emit-rolloff #:emit-occlusion
           #:emit-detune #:emit-fade
           #:emit-key
           #:mix #:mix-bus #:mix-gain #:mix-key))
(in-package #:lisp-graphics/wire/sound)

(defparameter +sounds-key+ "sounds"
  "The one slot a client holds the sound table in.

There is no key here for PLAY and there must not be one. A play is an event: two
identical ones are two sounds, and a cache that could not tell them apart would
eat the second and the game would lose a footstep whenever two fell on the same
beat.")

(defframe sounds ()
  (buses :vector)
  (table :raw))

(defframe play ()
  (clip :int)
  (name :string)
  (source :string)
  (gain :float)
  (x :float)
  (y :float)
  (z :float))

(defun emit-key (id)
  "The slot an emitter's state lands in on the client.

SPELLED HERE, BESIDE THE FRAME, for the reason LISP-GRAPHICS/SERVE/ECHO's docstring gives
about DRAWS-KEY: the key must be exactly the slot the receiver files the frame
under, and the only way two images agree about that is for one of them to say it
where both can read it. An emitter is keyed by its id alone -- not by its sound
-- because changing which clip a buzzing light is playing is a change to the
same emitter and not a second one."
  (concatenate 'string "emit:" id))

(defun mix-key (bus)
  "The slot a bus level lands in on the client. \"master\" is a bus here and
nowhere else: it is the one every other feeds, and it is turned the same way."
  (concatenate 'string "mix:" bus))

(defframe mix ()
  (bus :string)
  (gain :float))

(defframe emit ()
  (clip :int)
  (offset :float)
  (id :string)
  (name :string)
  (stop :bool)
  (x :float)
  (y :float)
  (z :float)
  (gain :float)
  (ref :float)
  (rolloff :float)
  (occlusion :float)
  (detune :float)
  (fade :float))
