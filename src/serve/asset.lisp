(defpackage #:lge2/serve/asset
  (:use #:cl)
  (:import-from #:lge2/serve/digest #:hash-of)
  (:local-nicknames (#:d #:lge2/data)
                    (#:bulk #:lge2/gl/bulk)
                    (#:fault #:lge2/run/fault)
                    (#:registry #:lge2/gl/registry)
                    (#:shake #:lge2/wire/handshake)
                    (#:sock #:lge2/serve/socket))
  (:documentation "Generated octets, named, and reachable over HTTP.

WHAT THIS IS FOR IS THE ONE TRANSPORT A BROWSER CACHE CANNOT HELP WITH. Every
declaration in this engine goes down one websocket as JSON with base64 blobs,
and src/serve/meter.lisp counted what that costs a connection to examples/stage:
932,647 of 1,043,771 bytes were one tileset, in two frames, and every connect
and every reconnect paid for it again. The same octets behind a URL are a
request the browser answers out of its own cache the second time.

THE URL IS CONTENT-ADDRESSED: /asset/<name>/<hash>, the hash over the octets. It
is what makes an immutable Cache-Control honest rather than a promise the server
would have to keep by hand -- the bytes at a URL cannot change, because changing
them changes the URL. It is also what makes a browser reuse them across reloads,
across reconnects and in a second tab, none of which a websocket frame can do.
NOT SRC/SERVE/PAGE'S ASSET-URL, which busts on FILE-WRITE-DATE: for octets that
were generated there is no file, PROBE-FILE fails, and it hands back the path
unchanged and says nothing. That is the wrong hook and using it would be a bug
that never announces itself.

LIVE REDECLARATION IS THE POINT AND NOT AN EDGE CASE. This engine's whole
authoring loop is redefining a texture at a REPL and watching the wall in front
of you change colour, so re-registering under one name mints a NEW hash and a
new URL and announces it -- and LEAVES THE OLD BODY FETCHABLE. A client that was
part way through fetching the old URL when the form was re-evaluated must not be
handed a 404 for its trouble; what it finishes with is a picture one revision
old, which the frame it is already being sent will replace. Superseded bodies expire after a five-minute download grace period; FORGET
removes all versions immediately. Normal GL declaration removal uses RETIRE,
which removes the current name immediately but keeps delivered URLs fetchable
through the same bounded grace period.

ONE TABLE OF NAMES AND ONE OF BODIES, and the body table is keyed by the whole
URL rather than by the hash. Two assets under different names holding identical
octets hash the same, and a single hash key would have one name's FORGET take
the other's body away with it.

AND IT IS THEREFORE THE ONLY PLACE THAT KNOWS HOW MUCH A CONNECTION COSTS. Every
declaration with bulk in it ends up registered here, so the table below IS the
set a joining client is about to fetch -- there is no second list to keep and
nothing for a game to declare twice. Measured on horror-v2 at the spawn: 111
assets and 40,414,130 octets, of which 37 MB is fourteen chunk meshes. That is
thirteen seconds on a twenty-five megabit line and a hundred and eight on three,
which is why a title screen that waited a fixed number of seconds for it was
wrong on nearly every real link.

SO THE SERVER STATES THE SET AND THE CLIENT SAYS WHERE IT HAS GOT TO. The count
goes out in a LOADING frame with the rest of the greeting; PROGRESS comes back
whenever the browser's tally moves, and %REPORT below is what receives it. The
comparison is arithmetic and lives here rather than in a game, because a game
asking whether the player has the world yet should be asking one function, not
reconstructing it out of two numbers and a rule about lost fetches.

THE SET IS THE IMAGE'S AND NOT ONE CLIENT'S, and that is a decision rather than
an omission. Every client of one image is greeted with every declaration that
image holds -- LGE2/GAME/SERVE:DECLARED is one list for everyone -- so a
per-client expected set would be the same number written down once per socket.
What is per client is the progress, because that is the only half that differs.

THERE ARE TWO SWITCHES AND THEY ARE THROWN AT DIFFERENT MOMENTS, ON PURPOSE.
Loading this file installs it as LGE2/GL/BULK's *SHIP* and *DROP*, so a large
declaration registers an asset whether or not anything is listening on a port;
that has to happen at load, because a game's SETUP declares its pictures before
its socket exists and a threshold that started applying half way through setup
would ship some of them and not others. SERVE is the other half and is a call:
it takes the route on the socket the game is already serving, and
LGE2/GAME/SERVE makes it for every game there is. As SYMBOLS and not #'FUNCTION
objects, so that redefining either at a REPL is in effect on the next
declaration rather than on the next image.")
  (:export #:asset #:defasset #:url-of #:octets-of #:retire #:forget #:serve #:unserve
           #:named #:assets #:route #:hash-of #:+route+
           #:name #:hash #:octets #:content-type #:url
           #:expected #:expected-octets #:frame
           #:progress-of #:loaded-p #:elapsed #:forget-client
           #:said-loaded #:*announce*))
(in-package #:lge2/serve/asset)

(defvar *assets* (d:table)
  "Asset name to the ASSET now registered under it.")

(defvar *bodies* (d:table)
  "URL to the ASSET that answers it, including the ones a redeclaration
replaced. This is what the route reads and it is the reason an old URL goes on
working.")

(defparameter +prefix+ "/asset/")

(defparameter +route+ :asset
  "The name SERVE installs the route under. Named, so a second SERVE replaces
rather than doubles and UNSERVE has something to take back.")

(defclass asset ()
  ((name :initarg :name :reader name)
   (hash :initarg :hash :reader hash)
   (octets :initarg :octets :reader octets)
   (content-type :initarg :content-type :reader content-type)
   (url :initarg :url :reader url))
  (:documentation "One body: the octets, what to call them, and the one URL they
will ever be at. Every slot is derived at registration and none of them moves
afterwards, which is what CONTENT-ADDRESSED means here."))

(defmethod print-object ((a asset) stream)
  (print-unreadable-object (a stream :type t)
    (format stream "~a ~:d octets ~a" (name a) (length (octets a)) (hash a))))

(defun named (name)
  (d:at (d:all *assets*) name))

(defun assets ()
  (sort (d:vals (d:all *assets*)) #'string< :key #'name))

(defun url-of (name)
  "The URL the asset called NAME is at now, or NIL."
  (let ((found (named name)))
    (and found (url found))))

(defun octets-of (name)
  (let ((found (named name)))
    (and found (octets found))))

(defun %checked (name octets type)
  "OCTETS as a specialised octet vector, or an error saying what arrived.

Every check is before the KEEP!, which is the rule every registry here follows:
what a caller gets for handing in a general vector of numbers is an error where
it was said, rather than a 200 with an empty body an hour later. Clack writes
only a specialised vector and drops anything else into a log."
  (unless (and (stringp name) (plusp (length name)))
    (error "an asset is registered under ~s; a name is a string with ~
            something in it" name))
  (unless (stringp type)
    (error "asset ~a declares content type ~s; that is a string" name type))
  (unless (typep octets '(vector (unsigned-byte 8)))
    (error "asset ~a is ~s; an asset is a vector of octets" name
           (type-of octets)))
  (if (typep octets '(simple-array (unsigned-byte 8) (*)))
      octets
      (coerce octets '(simple-array (unsigned-byte 8) (*)))))

(defvar *retirement-lock* (bordeaux-threads:make-lock "asset retirement"))
(defvar *retired-at* (make-hash-table :test 'equal))
(defvar *retired-grace-seconds* 300)
(defvar *retired-scan-at* nil)

(defun sweep-retired (&key (now (get-internal-real-time)) force)
  "Release superseded bodies after a five-minute download grace period.
Current URLs are never retired. An HTTP response already holds its own vector."
  (when (or force (null *retired-scan-at*)
            (>= (- now *retired-scan-at*) (* 30 internal-time-units-per-second)))
    (bordeaux-threads:with-lock-held (*retirement-lock*)
      (setf *retired-scan-at* now)
      (d:do-map (url body (d:all *bodies*))
        (if (eq body (named (name body)))
            (remhash url *retired-at*)
            (let ((since (gethash url *retired-at*)))
              (cond ((null since) (setf (gethash url *retired-at*) now))
                    ((>= (- now since) (* *retired-grace-seconds* internal-time-units-per-second))
                     (d:drop! *bodies* url) (remhash url *retired-at*))))))
      (maphash (lambda (url stamp) (declare (ignore stamp))
                 (unless (d:at (d:all *bodies*) url) (remhash url *retired-at*))) *retired-at*))))

(defun asset (name octets &key (type "application/octet-stream"))
  "Register OCTETS under NAME and answer the URL they are now at.

Redeclaring replaces what NAME means and mints a new URL, because the hash is
over the octets; the URL it replaces remains available through the retirement grace period. The
notification follows the KEEP!, so an asset that fails a check notifies nothing
and what was registered before it is what is still registered."
  (let* ((body (%checked name octets type))
         (hash (hash-of body))
         (found (make-instance 'asset
                               :name name :hash hash :octets body
                               :content-type type
                               :url (format nil "~a~a/~a" +prefix+ name hash))))
    (bordeaux-threads:with-lock-held (*retirement-lock*)
      (d:keep! *bodies* (url found) found)
      (d:keep! *assets* name found)
      (remhash (url found) *retired-at*))
    (registry:changed :asset name)
    (url found)))

(defmacro defasset (name octets &body options)
  `(asset ,name ,octets ,@options))

(defun retire (name &key (now (get-internal-real-time)))
  "Remove NAME from current declarations, retaining delivered URLs briefly.
A queued HTTP fetch can outlive the declaration's removal from the render graph.
Use the existing bounded retirement sweep; repeated removal never extends it."
  (let ((had nil))
    (bordeaux-threads:with-lock-held (*retirement-lock*)
      (setf had (named name))
      (when had
        (d:drop! *assets* name)
        (d:do-map (at body (d:all *bodies*))
          (when (and (string= name (name body)) (not (gethash at *retired-at*)))
            (setf (gethash at *retired-at*) now)))))
    (when had (registry:changed :asset name) name)))

(defun forget (name)
  "Drop the asset called NAME and every body ever registered under it.

FORGET releases all versions immediately, including those in the grace period. Keeping them is what a mid-fetch client is
owed across a redeclaration; keeping them forever is a leak of exactly the size
of the thing an author is iterating on.

Silent about a name nobody registered, so unwinding is unconditional and a
FORGET of a small declaration that never shipped an asset says nothing to the
registry -- there was no change to announce."
  (let ((had (named name)))
    (when had
      (bordeaux-threads:with-lock-held (*retirement-lock*)
        (d:drop! *assets* name)
        (d:do-map (at body (d:all *bodies*))
          (when (string= name (name body))
            (d:drop! *bodies* at) (remhash at *retired-at*))))
      (registry:changed :asset name)
      name)))

(defvar *progress* (d:table)
  "Session id to (held octets waiting lost first-heard last-heard took page-ms),
the last PROGRESS that client sent and what the arithmetic over it came to.

TOOK IS FROZEN AT THE MOMENT THE CLIENT FIRST HELD EVERYTHING and is NIL until
then. It has to be kept rather than derived, because a player who walks into new
geometry registers new assets and falls behind again -- so the live figure goes
on growing for the rest of the session and the one anybody wanted is the one from
the connect.

INTERNAL TIME AND NOT UNIVERSAL, because what is wanted is a duration and
GET-UNIVERSAL-TIME has a resolution of one second -- which is the whole of a fast
load and half of an ordinary one.")

(defun said-loaded (id seconds)
  "Say what it cost that client to get the world.

The number all of this is for: how long a player waits between opening the page
and holding the game. Both clocks, because they answer slightly different
questions -- this image measures from the greeting that named the set, and the
page from the first thing it went and asked for."
  (let ((p (progress-of id)))
    (format t "~&; ~a has the world: ~d assets, ~,1f MB, ~,1f s ~
               (~,1f s on the page, ~,1f MB/s)~%"
            id (expected) (/ (expected-octets) 1048576.0) seconds
            (getf p :page-seconds)
            (if (plusp (getf p :page-seconds))
                (/ (getf p :octets) 1048576.0 (getf p :page-seconds))
                0.0))))

(defvar *announce* 'said-loaded
  "Called with the session id and the seconds it took, once, when a client
finishes fetching everything the image had registered. NIL says nothing.

A SYMBOL AND NOT A FUNCTION OBJECT, so redefining the default at a REPL is in
effect on the next client rather than on the next image -- and so a game that
wants the number somewhere other than the log replaces one variable.")

(defun expected ()
  "How many assets a client joining now is going to fetch."
  (d:size (d:all *assets*)))

(defun expected-octets ()
  (let ((n 0))
    (d:do-map (at body (d:all *assets*))
      (declare (ignore at))
      (incf n (length (octets body))))
    n))

(defun frame ()
  "The LOADING frame that states the set, for the greeting to carry."
  (shake:loading :assets (expected) :octets (expected-octets)))

(defun elapsed (id)
  "How long that client took to get the world, in seconds, or NIL for one that
has said nothing.

The frozen figure once there is one, and the live one until then -- which is
what makes it readable while a loading screen is still up as well as after."
  (let ((row (d:at (d:all *progress*) id)))
    (when row
      (or (seventh row)
          (/ (float (- (sixth row) (fifth row)) 1.0)
             internal-time-units-per-second)))))

(defun progress-of (id)
  "What the client called ID last said it was holding, as a plist, or NIL.

:HELD and :LOST are counts of assets, :OCTETS is how many bytes those were,
:WAITING is fetches in flight, :SECONDS is how long it has taken so far by this
image's clock and :PAGE-SECONDS by the browser's own, and
:ASSETS and :BYTES are what this image expects -- so a caller drawing a loading
bar has both ends of the fraction without asking twice.

AND A BAR SHOULD BE DRAWN OUT OF THE BYTES AND NOT THE COUNT. Measured on
horror-v2: 94 of 111 assets are footstep clips totalling 2.3 MB, and 14 chunk
meshes are the other 37 MB. Counting assets, the bar reaches 85 per cent in the
first second and a half and then crawls for twenty; counting octets, it fills at
the rate the line is actually delivering."
  (let ((row (d:at (d:all *progress*) id)))
    (when row
      (list :held (first row) :octets (second row) :waiting (third row)
            :lost (fourth row) :seconds (elapsed id)
            :page-seconds (/ (eighth row) 1000.0)
            :assets (expected) :bytes (expected-octets)))))

(defun loaded-p (id)
  "Whether the client called ID is holding everything this image registered.

HELD PLUS LOST AND NOT HELD ALONE. A fetch that failed is never going to arrive,
and the page already said so by name; a caller waiting on HELD by itself would
wait for it for the rest of the session, which is a loading screen that never
ends.

AT LEAST ONE REPORT IS REQUIRED EVEN WHEN THE IMAGE HAS NOTHING TO SHIP. A game
with no assets would otherwise be loaded before its client had connected, which
is true and useless: what a caller means by this question is that the browser has
answered, and a browser that has not answered has answered nothing."
  (let ((row (d:at (d:all *progress*) id)))
    (and row (>= (+ (first row) (fourth row)) (expected)))))

(defun forget-client (id)
  (d:drop! *progress* id)
  nil)

(defun %sweep ()
  "Drop what is remembered about clients that have gone.

HERE AND NOT ON A CLOSE HOOK. Nothing in the engine holds a hook for a client
leaving -- SOCK:*ON-LEAVE* belongs to whoever is running the game -- and taking
one for this would be a public variable claimed for a table of six fixnums.
Sweeping on the way past bounds it by the clients that exist, which is what the
close hook would have bought."
  (let ((live (sock:ids)))
    (d:do-map (at row (d:all *progress*))
      (declare (ignore row))
      (unless (member at live :test #'string=)
        (d:drop! *progress* at)))))

(defun %report (id parsed)
  "One PROGRESS frame from a client.

ONCE PER CLIENT AND NOT ONCE PER EDGE. Holding everything is not a state a client
stays in: a player who walks into new geometry has more assets registered under
them, falls behind, and catches up again, so a hook that fired on every crossing
would report a load a dozen times a walk. TOOK is what remembers, and it is also
the number -- the seconds this took, taken at the crossing rather than read off a
clock that goes on running."
  (let* ((now (get-internal-real-time))
         (was (d:at (d:all *progress*) id))
         (took (and was (seventh was)))
         (held (shake:progress-held parsed))
         (lost (shake:progress-lost parsed))
         (first-heard (if was (fifth was) now))
         (donep (>= (+ held lost) (expected)))
         (seconds (/ (float (- now first-heard) 1.0)
                     internal-time-units-per-second)))
    (d:keep! *progress* id
             (list held (shake:progress-octets parsed)
                   (shake:progress-waiting parsed) lost
                   first-heard now
                   (or took (and donep seconds))
                   (shake:progress-millis parsed)))
    (%sweep)
    (when (and *announce* donep (null took))
      (fault:attempt (lambda () (funcall *announce* id seconds))
                     "announcing a loaded client"))))

(defun route (env path)
  "SOCK:*EXTRA-ROUTES* entry. Declines anything that is not under /asset/.

A PATH THAT IS NOT AN ASSET IS DECLINED AND AN ASSET THAT IS NOT HERE IS A 404,
and the difference matters: declining lets the page, the bundle and the game
socket go on being answered by the routes after this one, while a 404 is this
route saying it owns the path and there is nothing at it. What produces the
second is a URL whose octets have been forgotten, which is exactly what a very
old bookmark of a live-edited texture is."
  (declare (ignore env))
  (when (and (>= (length path) (length +prefix+))
             (string= +prefix+ path :end2 (length +prefix+)))
    (let ((found (d:at (d:all *bodies*) path)))
      (if found
          (sock:serve-bytes (octets found) (content-type found)
                            :cache-control "public, max-age=31536000, immutable")
          (list 404 '(:content-type "text/plain") (list "no such asset"))))))

(defun serve ()
  "Answer /asset/ on the socket the game is already serving, take the PROGRESS
frame, and answer the route's name. Nothing to restart and nothing to configure,
the way the relay's own route is taken."
  (sock:on "progress" '%report)
  (sock:route +route+ #'route))

(defun unserve ()
  (sock:forget "progress")
  (sock:unroute +route+))

(setf bulk:*ship* 'asset
      bulk:*drop* 'retire)
