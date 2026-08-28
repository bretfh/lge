(defpackage #:lge2/audio/sound
  (:use #:cl)
  (:local-nicknames (#:d #:lge2/data)
                    (#:registry #:lge2/gl/registry)
                    (#:bulk #:lge2/gl/bulk)
                    (#:wire #:lge2/wire/sound))
  (:documentation "Every sound the game can make, declared in the image and sent
as one frame.

A SOUND IS A NAME, A HANDFUL OF CLIPS, A BUS, A GAIN, AN INTERVAL AND WHETHER IT
LOOPS. It holds no audio node and no decoded buffer: the image that declares it
has no speaker, exactly as the image that declares a texture has no card.

A CLIP IS OCTETS AND NOT A PATH. This is the one place this engine deliberately
departs from lge, whose sound table is a list of filenames under an asset root
and which therefore can only play a file somebody put on a disk. horror-lge
generates every asset it has; a synthesised drone that exists only as PCM in an
array is a first class clip here and needs no temporary file to become one.
FILE-OCTETS is a convenience for the case where the octets did come off a disk,
and it is a convenience and not the mechanism.

THE OCTETS GO OUT THROUGH THE ASSET PATH AND NEVER THROUGH THE SOCKET. CLIP-ASSET
below is the only place in this file that knows how a clip becomes fetchable, and
it currently stubs what src/serve/asset.lisp will do.

EVERY SOUND IS CHECKED AT DECLARATION AND ONE THAT FAILS DOES NOT REGISTER, for
the reason a texture is: each of these is a way to be quietly wrong. A sound with
no clips is a name the client will look up, find, and then pick a clip from an
empty list for, which is a throw inside a socket handler. A bus nobody declared
is a play that connects to nothing and is simply inaudible. A negative interval
is a throttle that can never elapse or that elapses backwards depending on which
side of the subtraction it lands, and neither is reported anywhere.

THE INTERVAL IS DECLARED WITH THE SOUND, NEVER PASSED BY A CALLER. lge's own note
at audio-defs.lisp:8-10 gives the reason and it is the right one: a caller cannot
get a throttle wrong that it does not hold. What lge then got wrong was the SCOPE
of that throttle, which is src/audio/throttle.lisp's business and not this file's.

GAIN IS THE SOUND'S OWN LOUDNESS AND THE BUS IS EVERYTHING ELSE'S. Mixing a clip
that was recorded hot against one that was not is a property of the recording and
belongs to the declaration; how loud sound effects are relative to music is a
property of the player's evening and belongs to a bus the client can turn at any
moment. lge had only the second kind, applied at play time to a cloned element,
which is why turning its volume down did nothing to anything already sounding.")
  (:export #:sound #:defsound #:sounds #:named #:forget
           #:name #:clips #:urls #:bus #:gain #:interval #:looping #:mime
           #:payload #:frame #:play-frame #:+buses+ #:+default-bus+
           #:clip-asset #:file-octets))
(in-package #:lge2/audio/sound)

(defvar *sounds* (d:table))

(defparameter +buses+
  '("music" "sfx" "voice" "ambience")
  "Every bus a sound may be declared on.

Written down here so that a typo is an error at the declaration and not a sound
that plays into a gain node nobody made. Four and not two because these are the
four groups a player is ever offered a slider for; a game wanting a fifth adds it
here, which is a line, and the client makes a node for whatever this list says.

The master gain is not in the list. It is not a bus a sound can be declared on:
it is the one every bus feeds, and it exists whether or not anything is
declared.")

(defparameter +default-bus+ "sfx")

(defclass sound ()
  ((name :initarg :name :reader name)
   (clips :initarg :clips :reader clips)
   (urls :initarg :urls :reader urls)
   (bus :initarg :bus :reader bus)
   (gain :initarg :gain :reader gain)
   (interval :initarg :interval :reader interval)
   (looping :initarg :looping :reader looping)
   (mime :initarg :mime :reader mime)
   (payload :initarg :payload :reader payload))
  (:documentation "One named sound, with its wire entry already built.

PAYLOAD IS THE ENCODED ENTRY AND IT IS BUILT ONCE, HERE, the way a texture's
frame is. It is small, unlike a texture's, but it is built at declaration for the
other half of that reason: a resend must not be able to disagree with what was
checked, and an entry assembled at send time is an entry assembled from slots
that could have been written to since.

URLS IS WHAT THE WIRE CARRIES AND CLIPS IS WHAT THE ASSET PATH HOLDS. Keeping the
octets is what makes FORGET able to take them back down again; lge freed nothing
it ever loaded."))

(defmethod print-object ((s sound) stream)
  (print-unreadable-object (s stream :type t)
    (format stream "~a ~d clip~:p on ~a~@[ looping~]"
            (name s) (length (clips s)) (bus s) (looping s))))

(defun named (name) (d:at (d:all *sounds*) name))

(defun sounds () (sort (d:vals (d:all *sounds*)) #'string< :key #'name))

(defun clip-asset (verb name &optional octets (type "audio/ogg"))
  "Put a clip's octets where a browser can GET them, or take them back down.

VERB is :KEEP, which answers the URL the octets are now reachable at, or :DROP,
which answers nothing. THIS IS THE ONLY FUNCTION IN THIS FILE THAT KNOWS HOW A
CLIP BECOMES FETCHABLE, and it is deliberately the only one.

THIS WAS A STUB FOR A WHILE AND THE STUB SHIPPED. It answered a URL of its own
invention while the asset path was being written beside it, the two tracks were
merged, and these two lines were never written -- so every sound this engine has
ever declared handed the browser a URL that answered 404, and the page said
\"could not be decoded\" about a body reading no such asset. Nothing caught it
because nothing had ever fetched a clip: the checks read the URL and agreed it
was a string. There is a check now that asks the server for one.

ALWAYS, AND NOT WHEN IT IS BIG. LGE2/GL/BULK's limit is the answer to whether a
frame or a second request is cheaper, and a sound is not asking that question --
the sounds frame has no field an octet could ride in at any size."
  (if (eq verb :keep)
      (bulk:ship :sound name (list octets) :type type :always t)
      (bulk:unship :sound name)))

(defun %clip-name (name index)
  "The asset name of clip INDEX of the sound called NAME.

The sound's name and the index, so that redeclaring a sound with fewer clips
leaves no orphan behind: the names it keeps are the names it had. The kind goes
in front of it by LGE2/GL/BULK:ASSET-NAME and not here, which is what keeps a
sound called floor from taking a texture called floor's octets down with it."
  (format nil "~a/~d" name index))

(defun file-octets (path)
  "The file at PATH as octets.

Here for the same reason PNG-OCTETS is in src/gl/texture.lisp: reading a file is
not what declaring is, and the declaration takes bytes whether they were read or
made. No decoding and no inspection -- what the browser is handed is what was on
the disk, and whether the browser can decode it is a question only the browser
can answer."
  (with-open-file (in path :element-type '(unsigned-byte 8))
    (let ((out (make-array (file-length in) :element-type '(unsigned-byte 8))))
      (read-sequence out in)
      out)))

(defun %clips (name clips)
  "Check CLIPS and answer them as a list.

A sound with nothing to play is the check this exists for. The client looks a
name up, finds it, and picks a clip at random from what it found; an empty list
there is an index into nothing inside a socket handler, which on the browser is
a throw with no stack anybody will read."
  (unless (and clips (listp clips))
    (error "sound ~a declares ~s as its clips; a sound is a list of one or more ~
            octet vectors, and one with none is a name the client will find and ~
            then have nothing to play"
           name clips))
  (loop :for octets :in clips
        :for index :from 0
        :do (unless (typep octets '(vector (unsigned-byte 8)))
              (error "clip ~d of sound ~a is ~s; a clip is a vector of octets, ~
                      encoded however the browser will take it"
                     index name (type-of octets)))
            (when (zerop (length octets))
              (error "clip ~d of sound ~a is empty; decodeAudioData rejects an ~
                      empty buffer and a rejected promise is not an error ~
                      anything on the page will catch"
                     index name)))
  clips)

(defun %bus (name bus)
  (unless (member bus +buses+ :test #'equal)
    (error "sound ~a is on bus ~s; it must be one of ~{~a~^ ~}. A bus nobody ~
            declared is a gain node the client never made, and a play that ~
            connects to nothing is inaudible with nothing anywhere reporting it"
           name bus +buses+))
  bus)

(defun %interval (name interval)
  (unless (and (realp interval) (<= 0 interval))
    (error "sound ~a declares a minimum interval of ~s; that is a count of ~
            milliseconds and it cannot be negative. A negative gap is a ~
            comparison against a clock difference that is always the wrong way ~
            round, so the sound is either never throttled or never played, and ~
            which of the two depends on the sign of a subtraction nobody sees"
           name interval))
  (float interval 1.0))

(defun %gain (name gain)
  (unless (and (realp gain) (<= 0 gain))
    (error "sound ~a declares a gain of ~s; a gain is a multiplier and cannot ~
            be negative. A negative one inverts the waveform, which is silent ~
            against nothing and audible against everything else on the bus"
           name gain))
  (float gain 1.0))

(defun %payload (name bus gain interval looping urls)
  (let ((entry (make-hash-table :test 'equal)))
    (setf (gethash "name" entry) name
          (gethash "bus" entry) bus
          (gethash "gain" entry) gain
          (gethash "interval" entry) interval
          (gethash "loops" entry) (and looping t)
          (gethash "clips" entry) (coerce urls 'vector))
    entry))

(defun %drop-clips (s)
  (loop :for index :from 0 :below (length (clips s))
        :do (clip-asset :drop (%clip-name (name s) index))))

(defun %keep-clips (name clips mime)
  (loop :for octets :in clips
        :for index :from 0
        :collect (clip-asset :keep (%clip-name name index) octets mime)))

(defun forget (name)
  "Drop the sound called NAME, and drop its clips out of the asset path with it.

BOTH HALVES. lge freed nothing it ever loaded -- no Audio element, no GL object,
nothing -- and a clip is a hundred kilobytes that the server would otherwise go
on serving under a name no client has any reason to ask for again. Notified the
way a declaration is, because a client holding a sound the server has dropped is
as wrong as one holding a stale sound, and looking the name up is what tells the
two apart."
  (let ((held (named name)))
    (when held (%drop-clips held)))
  (d:drop! *sounds* name)
  (registry:changed :sound name))

(defun sound (name &key clips (bus +default-bus+) (gain 1.0) (interval 0.0)
                     looping (mime "audio/ogg") &allow-other-keys)
  "Declare NAME as a sound: CLIPS, of which the client plays one at random, on
BUS, at GAIN, no more often than every INTERVAL milliseconds per source.

Answers the name, as every registering function in this tree does. Redeclaring
replaces: the old clips come out of the asset path first, so an edit at a REPL
does not leave the previous take being served forever under a name nothing asks
for. The notification follows the KEEP!, so a sound that fails a check notifies
nothing and the client goes on holding the last version that was valid.

LOOPING is what music is and what a one-shot is not, and it is declared rather
than asked for at play time for the same reason the interval is. It also decides
which of the two things a play frame means: a one-shot starts another clip and a
loop asks for a loop to be sounding, which is not the same request and is the
distinction lge's zone music got wrong."
  (%clips name clips)
  (%bus name bus)
  (%interval name interval)
  (%gain name gain)
  (let ((held (named name)))
    (when held (%drop-clips held)))
  (let ((urls (%keep-clips name clips mime)))
    (d:keep! *sounds* name
             (make-instance 'sound
                            :name name :clips clips :urls urls :bus bus
                            :gain (%gain name gain)
                            :interval (%interval name interval)
                            :looping (and looping t) :mime mime
                            :payload (%payload name bus (%gain name gain)
                                               (%interval name interval)
                                               looping urls))))
  (registry:changed :sound name)
  name)

(defmacro defsound (name &body options)
  `(sound ,name ,@options))

(defun frame ()
  "Every declared sound, and every bus there is, as one frame.

THE BUSES GO EVEN WHEN NOTHING IS DECLARED ON THEM. A player turning the music
down before any music has played is turning a gain node that must therefore
already exist, and a bus the client only makes when it first hears a sound on it
is a slider that does nothing until the first note."
  (wire:sounds :buses (coerce +buses+ 'vector)
               :table (coerce (mapcar #'payload (sounds)) 'vector)))

(defun play-frame (name &key source gain x y z)
  "Ask every client to play NAME.

SOURCE is whoever is making the noise, and it is what the throttle counts apart:
two of them inside one interval are two sounds, and one of them twice is one.
Absent is its own throttle and not an exemption from throttling.

X, Y and Z are where it happened, in the same space the view frame's eye is in.
All three or none: two of the three is a position with a coordinate the client
would have to invent, and the invented one would be zero, which is a real place.

GAIN multiplies the declared gain rather than replacing it, so a distant footstep
is a footstep at a fraction and not a footstep remixed.

Refuses a name nobody declared. A play for a sound the client does not hold is a
line in a console nobody is reading; here it is an error where the game said it."
  (unless (named name)
    (error "no sound named ~a is declared, so nothing can be asked to play it"
           name))
  (unless (or (and (null x) (null y) (null z))
              (and x y z))
    (error "play of ~a was given ~s ~s ~s as a position; a position is all three ~
            or none, and a missing coordinate would have to be invented as zero, ~
            which is a real place in the world"
           name x y z))
  (wire:play :name name :source source :gain gain :x x :y y :z z))
