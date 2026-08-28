(defpackage #:lge2/wire/sound
  (:use #:cl #:lge2/wire/frame)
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
sound is not in the world and that the declared gain stands.")
  (:export #:sounds #:sounds-buses #:sounds-table
           #:play #:play-name #:play-source #:play-gain
           #:play-x #:play-y #:play-z #:+sounds-key+))
(in-package #:lge2/wire/sound)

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
  (name :string)
  (source :string)
  (gain :float)
  (x :float)
  (y :float)
  (z :float))
