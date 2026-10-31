(defpackage #:lge2/serve/echo
  (:use #:cl)
  (:local-nicknames (#:d #:lge2/data))
  (:documentation "The last payload a client was sent under a key, so that the
same bytes do not go twice.

WHAT IS COMPARED IS THE PAYLOAD AND NEVER THE INPUTS THAT BUILT IT. The engine
has the string in its hand at the moment it is about to write it; holding on to
that string and comparing the next one against it is derived, it cannot go stale,
and it needs no list of anything. ~/git/cl/lge does the other thing and its own
sources are the argument against it: src/game-room.lisp:1967-1989 compares a
hand-written list of inputs and falls back on the JSON when that list is
inconclusive, and src/ui-tree.lisp:17-37 admits what that costs -- put something
on the HUD that reads a slot not named in the list and it draws once and then
stops changing. The list is load-bearing, a two hundred and fifty line test file
exists to police it, and it polices a second list beside it. There is no list
here to police.

IT FOLLOWS THAT MUTATING A FRAME AFTER SENDING IT CANNOT BREAK THIS. A game that
reuses one palette buffer, or edits the table it just broadcast, has changed
nothing this file is holding: what was remembered is the octets the encoder
produced at the instant of the send. A cache that remembered the frame object and
compared it later would be broken by exactly that, which is a second reason to
compare the bytes rather than the thing behind them.

THE KEY IS THE SLOT THE FRAME LANDS IN ON THE RECEIVER. It must be exactly that
and it may be coarser, never finer. Coarser costs savings and nothing else: two
frames sharing one key have different payloads, so each differs from the last and
both go every time. Finer is a lie about what the client is holding. Key a draws
frame by its pass, its mesh and its layout while the client files it under pass
and mesh alone, and a game that sends A, then B, then A again has the third one
suppressed as a repeat of the first while the client is still holding B. That
failure looks like a tick that died. It is why the keys the engine's own frames
want are spelled once, in the wire, where both images read them:
LGE2/WIRE/VIEW:DRAWS-KEY is the concatenation LGE2/CLIENT/RENDER's ACCEPT-DRAWS
files a draw under, and LGE2/WIRE/POSE:PALETTE-TEXTURE is the name a palette goes
up under.

OFF UNLESS A CALLER NAMES A KEY, AND THAT IS THE DEFENSIBLE DEFAULT RATHER THAN
THE TIMID ONE. Two reasons, either of which is enough. The first is that a
default-on cache would have to invent a key, and the only thing it could invent
one from is the frame's type: examples/stage sends four draws frames a tick for
four different passes, so keying on the type would have them cancel each other
and the picture would break. Nothing on the wire says which of a frame's fields
are its identity, and a table here saying so would be the list this file exists
to avoid. The second is that not every frame is a state. A PLAY frame is an
event: two identical ones are two sounds, and a cache that could not tell would
eat the second. So is EVALUATE, where two identical forms are two evaluations.
Naming a key is a caller saying this frame is a state, that this is which state,
and the engine is in no position to say either for it.

A FORCED SEND EXISTS BECAUSE A CLIENT CAN MISS A FRAME. Nothing here hears about
a frame that was written to a socket and never handled, and a client in that
position is not helped by being told nothing changed. FORCE sends and still
remembers, so one forced frame does not turn the cache off for good; FORGET drops
everything known about one client, which is the bigger hammer and what a
reconnect wants.

DECIDING AND REMEMBERING ARE ONE SWAP AND NOT A READ FOLLOWED BY A WRITE. This
file first shipped with the two apart and a docstring calling the gap between
them acceptable, on the grounds that the loser of the race sends a frame that was
already sent and a duplicate is the harmless way to be wrong. That was true and
beside the point: a table in a box already offers the pair as one operation and
taking it costs nothing. LGE2/DATA:SWAP! applies a pure function to what the box
holds and retries until nothing got in between, so the map a caller is answered
is the one its own application built. Every decision here is read back out of
that answer, which means no two threads can be told to send the same bytes and
no lock stands anywhere on the path.")
  (:export #:sendp #:forget #:clear #:held #:keys-of #:count-of #:fullp
           #:*on* #:*bound*))
(in-package #:lge2/serve/echo)

(defvar *on* t
  "Whether to compare at all. Off sends every frame whatever its key, which is
what this engine did before this file and what a game measuring against that
wants.")

(defparameter *bound* 64
  "How many keys one client may be remembered under.

THE TABLE IS BOUNDED BECAUSE A GAME MAY MINT KEYS FOREVER. A key built from
anything that moves -- an entity id, a frame number, a clock -- is a new key every
tick, and a table that grew with them would be a leak with a payload copy in every
row. At the bound a client stops learning new keys: a frame under a key already
remembered is still compared, and a frame under a new one is sent every time,
which costs bytes and draws correctly. It is said once per client on the way past,
because a game whose identities outnumber this should raise it deliberately rather
than wonder why the saving stopped.

Sixty-four because a game's identities are passes times meshes plus a rig or two,
and a game that has more than sixty-four of those is a game that knows it.")

(defvar *seen* (d:table)
  "Session id to what that client is holding.")

(defstruct (memo (:constructor %memo ()))
  (state (d:box (cons (d:no-map) nil)))
  (told (d:box nil)))

(defun %sent (memo)
  "What this client is holding: key to the payload it was last sent under it."
  (car (d:held (memo-state memo))))

(defun %for (id)
  "This client's memo, making one if there is none.

CLAIM AND NOT A KEEP!, so that two threads greeting and ticking the same client
at once are handed the same object rather than one of them quietly replacing the
other's table with an empty one."
  (or (d:at (d:all *seen*) id)
      (d:claim *seen* id (%memo))))

(defun held (id key)
  "The last payload the client called ID was sent under KEY, or NIL."
  (let ((memo (d:at (d:all *seen*) id)))
    (and memo (d:at (%sent memo) key))))

(defun keys-of (id)
  "Every key this client is remembered under, for reading at a REPL."
  (let ((memo (d:at (d:all *seen*) id)))
    (if memo (d:keys (%sent memo)) '())))

(defun count-of (id)
  (length (keys-of id)))

(defun fullp (id)
  "Whether this client has reached *BOUND* and stopped learning new keys."
  (>= (count-of id) *bound*))

(defun %same (had text)
  (cond ((and (stringp had) (stringp text)) (string= had text))
        ((and (consp had) (consp text))
         (and (string= (car had) (car text))
              (= (length (cdr had)) (length (cdr text)))
              (every #'equalp (cdr had) (cdr text))))))

(defun %decide (state key text force)
  "What this client holds once TEXT under KEY has been considered, and what was
decided about it.

PURE, BECAUSE IT RUNS AGAIN WHENEVER ANOTHER THREAD GETS THERE FIRST. Nothing is
printed here and nothing outside it is touched: a retried function that had done
either would have done it more than once. The bound is read here rather than
around the swap for the same reason a payload is -- a client one key short of
*BOUND* being offered two new keys at once must learn one of them and not both.

THE DECISION RIDES IN THE VALUE AND CANNOT RIDE IN THE MAP. Reading it back out
of the map afterwards was tried and is wrong: FSET:WITH answers the map it was
given when the value it is handed compares equal to the value already there, so a
forced resend of unchanged bytes leaves the map identical to the one before it and
there is nothing in it to tell the caller its write was the write that landed.
What a swap does answer is the pair this application built, which no other thread
holds, so the decision goes in the cdr where it is unambiguous by construction."
  (let* ((sent (car state))
         (had (d:at sent key)))
    (cond ((and had (not force) (%same had text)) (cons sent nil))
          ((or had (< (d:size sent) *bound*)) (cons (d:with sent key text) t))
          (t (cons sent :full)))))

(defun %say-full (memo id key)
  "Say once that this client has stopped learning keys.

Once per client and not once per frame, and the flag is turned with a CAS rather
than a SETF because two threads reaching the bound together would otherwise both
print. What it costs to be wrong here is a duplicate line, which is why this is
the only place a race would have been tolerable and is still not left open."
  (when (d:cas (memo-told memo) nil t)
    (format t "~&; ~a is holding ~d frame keys and will not learn ~a. ~
               Frames under a key it has not got go every time, which costs ~
               bytes and draws correctly. Raise lge2/serve/echo:*bound* if the ~
               game really has that many things to draw~%"
            id *bound* key)))

(defun sendp (id key text &optional force)
  "Whether TEXT should go to the client called ID under KEY, remembering it if
it does.

The whole of the mechanism. A NIL key is a caller who has not said what this
frame is, so it goes: that is every frame this engine sent before this file
existed and every frame a game has not thought about since. FORCE goes and is
still remembered, so the frame after it is compared against what actually landed.

ONE SWAP DECIDES AND REMEMBERS, and the answer comes back in the pair that swap
built. Three of them: T, so these bytes were not there and now are; NIL, so this
client is holding them already and nothing was written; :FULL, so it is at
*BOUND* and the frame goes without being remembered, which costs bytes and draws
correctly. Two threads offering the same payload at the same instant are answered
T and NIL, in some order, and never T and T."
  (cond ((or (not *on*) (null key)) t)
        (t (let* ((memo (%for id))
                  (decided (cdr (d:swap! (memo-state memo)
                                         #'%decide key text force))))
             (cond ((eq decided :full) (%say-full memo id key) t)
                   (decided t)
                   (t nil))))))

(defun forget (id)
  "Forget everything the client called ID was holding.

Called when that client goes, so the table is bounded by the clients that exist
as well as by *BOUND*. Also the way to make the next of everything go to a client
whose state is in doubt."
  (d:drop! *seen* id)
  nil)

(defun clear ()
  (d:clear! *seen*)
  nil)
