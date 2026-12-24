(defpackage #:lisp-graphics/wire/handshake
  (:use #:cl #:lisp-graphics/wire/frame)
  (:documentation "The frames the engine itself sends, before any game has said
anything.

WELCOME goes out the moment a socket opens and carries the server's schema hash.
HELLO comes back with the client's. If they differ, the bundle in the browser
was built from different sources than the image serving it, and every later
frame is a guess: the server says so with FAULT and stops rather than letting a
renderer look broken for an hour.

READY IS A DIFFERENT QUESTION FROM HELLO AND ARRIVES SECONDS LATER. Hello says
the two images agree; ready says the browser has drawn. Between them it boots a
whole Lisp, compiles a shader and uploads a mesh, and the meter caught what that
costs: examples/flock spent 99.8 per cent of a connection -- one megabyte, fifty
five frames -- broadcasting boid positions at a page that could not draw any of
them. A greeting is worth sending to a client that cannot yet draw, because it
is what lets it start. A tick is not.

LOADING AND PROGRESS ARE THE SAME QUESTION FROM THE TWO ENDS AND NEITHER END CAN
ANSWER IT ALONE. Everything with bulk in it -- a mesh, a picture, a clip, an
impulse response -- rides HTTP rather than this socket, so the frame that
announces one carries a URL and the octets land some seconds later. The server is
the only side that knows how many of those there are going to be, because the set
is its own registry; the client is the only side that knows how many have
actually landed, because it is the side doing the fetching. So the server states
the set once, in LOADING, and the client says where it has got to in PROGRESS,
and between the two either side can say whether the game is here yet.

MEASURED BEFORE IT WAS BUILT, on horror-v2: 111 assets and 40,414,130 octets at
the spawn, of which 37 MB is fourteen meshes. That is thirteen seconds on a
twenty-five megabit line and a hundred and eight on three, which is why a title
screen that waited a fixed number of seconds was wrong on nearly every real link
and wrong in the direction that hands the player an empty room.

LOST IS COUNTED BECAUSE THE ALTERNATIVE IS A LOADING SCREEN THAT NEVER ENDS. A
fetch that failed is never going to arrive, and a server watching only HELD would
wait for it forever; HELD plus LOST against the expected count is a question that
always terminates.

THERE ARE TWO CLOCKS AND BOTH OF THEM ARE WANTED. How long the load is taking is
the number a loading screen is drawn out of, so the page has to hold it whether
or not anyone else does -- LISP-GRAPHICS/CLIENT/LOADING keeps it, and MILLIS carries what
it says. The server times the same load itself, from the greeting that named the
set to the report that says it is here, because that is the figure that includes
what the page took to get going and is the one to put in a log. They measure from
instants a fraction of a second apart and neither is a correction of the other.

No :LOCAL-NICKNAMES: the client loads this file.")
  (:export #:welcome #:hello #:ready #:fault #:loading #:progress
           #:welcome-id #:welcome-schema #:hello-schema #:ready-frames
           #:fault-about #:fault-detail
           #:loading-assets #:loading-octets
           #:progress-held #:progress-octets #:progress-waiting #:progress-lost
           #:progress-millis
           #:+loading-key+))
(in-package #:lisp-graphics/wire/handshake)

(defframe welcome ()
  (id :string)
  (schema :int))

(defframe hello (:from :client)
  (schema :int))

(defframe ready (:from :client)
  (frames :int))

(defframe fault ()
  (about :string)
  (detail :string))

(defparameter +loading-key+ "loading"
  "The slot a client holds the expected set in. One per client, so a set that
grows resends and a set that has not changed costs nothing.")

(defframe loading ()
  (assets :int)
  (octets :int))

(defframe progress (:from :client)
  (held :int)
  (octets :int)
  (waiting :int)
  (lost :int)
  (millis :int))
