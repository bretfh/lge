(defpackage #:lge2/client/asset
  (:use #:cl #:jscl/ffi)
  (:import-from #:lge2/client/js #:say #:complain)
  (:import-from #:lge2/client/loading #:ask #:land #:drop)
  (:documentation "Octets fetched over HTTP, held by the URL they came from.

WHY THERE IS A SECOND WAY IN AT ALL. Everything else this client holds arrived
down the websocket, and a websocket message is the one thing a browser cache
cannot help with: the same tileset is paid for on every connect, every reconnect
and every tab. A URL is fetched once and reused, and because the server makes it
content-addressed the cache entry can never be the wrong bytes.

THE .THEN CHAIN IS TWO PROMISES DEEP AND BOTH HAVE TO BE SAID. fetch answers a
promise of a RESPONSE, whose headers are in but whose body is not; the body is a
second promise, and response.arrayBuffer() is what asks for it. Taking the
Response for the bytes is the mistake this shape exists to make impossible, and
it fails by handing a renderer an object rather than an array, which is a type
error a long way from here. It worked through the FFI exactly as written, with
CL lambdas passed straight into both .then calls and no wrapper of any kind, and
the ArrayBuffer came back as something (new #j:Uint8Array buffer) takes.

A HANDLER-CASE HERE CATCHES THE SYNCHRONOUS THROW AND NOTHING ELSE. A rejected
promise is not a CL condition and no handler on this side will ever see one, so
every .then is given its second argument as well: the first is for a fetch that
answered, the second for one that never did. Missing either is a page that
stops drawing with nothing said anywhere, which is the failure this whole client
is written to make impossible.

TWO FETCHES OF ONE URL IN FLIGHT IS TWO FETCHES AND THAT IS ON PURPOSE. Holding
a table of promises to join the second caller onto the first is a mechanism, and
what it would save is a request the browser's own cache and connection reuse
already collapse. The cache below is about the second FRAME naming a URL, which
is the case that actually happens: a reconnect re-sends every declaration.

FETCHING-P IS HOW THE RENDERER TELLS LATE FROM MISSING. Everything in this
client used to arrive in the order the server sent it, so a pass binding a
texture the client did not hold was wrong and stayed wrong, and it was said
once, in red, at the top of the page. With a fetch in it that is no longer true:
for a few frames a name is simply not here YET, and a screenshot of examples/
stage taken while the tileset was still on the wire showed a correct picture
under a fault banner about the picture it was showing. So the count is kept and
a name that is not here while something is outstanding is a note in the console
rather than a fault on the page. It goes back to being a fault the moment
nothing is in flight, because then it is one again.")
  (:export #:once #:forget-said #:fetch-bytes #:cached #:forget-cached #:cache-size #:fetching-p))
(in-package #:lge2/client/asset)

(defvar *cache* '()
  "URL to the Uint8Array fetched from it. An alist rebuilt on write, the way
every registry in this client is: there is no DEFCLASS and no DEFSTRUCT here and
this is not going to be the first.")

(defvar *outstanding* 0
  "How many fetches have been asked for and not yet answered one way or the
other. Every path out of FETCH-BYTES puts one back, including the failures:
a counter that only ever went up would leave the renderer forgiving a missing
name forever, which is the complaint it exists to make.")

(defun fetching-p ()
  (plusp *outstanding*))

(defun cached (url)
  "The bytes already fetched from URL, as a Uint8Array, or NIL."
  (cdr (assoc url *cache* :test #'string=)))

(defun cache-size ()
  (length *cache*))

(defun forget-cached (url)
  (setf *cache* (remove url *cache* :key #'car :test #'string=))
  url)

(defun %keep (url bytes)
  (setf *cache* (cons (cons url bytes)
                      (remove url *cache* :key #'car :test #'string=)))
  bytes)

(defun %done (bytes)
  "One fetch has settled, whichever way it went.

BYTES OR NIL, AND NOT TWO FUNCTIONS. Every path out of a fetch comes through
here, so making the answer an argument is what stops one of them putting the
outstanding count back and forgetting to say what happened to the tally."
  (setf *outstanding* (max 0 (- *outstanding* 1)))
  (if (eq bytes nil) (drop) (land (oget bytes "length"))))

(defun %body (url response then)
  "The second promise: the response's body as a Uint8Array, handed to THEN."
  (let ((buffering ((oget response "arrayBuffer"))))
    ((oget buffering "then")
     (lambda (buffer)
       (let ((bytes (new #j:Uint8Array buffer)))
         (%keep url bytes)
         (%done bytes)
         (say (concatenate 'string "fetched " url))
         (funcall then bytes)))
     (lambda (reason)
       (declare (ignore reason))
       (%done nil)
       (complain (concatenate 'string "the body of " url
                              " never arrived whole"))))))

(defun %answered (url response then)
  (let ((status (oget response "status")))
    (if (= status 200)
        (%body url response then)
        (progn
          (%done nil)
          (complain (concatenate 'string url " answered "
                                 (clstring (#j:String status))
                                 " rather than the octets that were asked for"))))))

(defun fetch-bytes (url then)
  "Fetch URL and call THEN with a Uint8Array of what came back.

Called again with a URL already held, THEN runs immediately and nothing goes out
on the network. That is what makes a reconnect cheap: the server re-sends every
declaration, and a declaration whose bytes have not changed names the URL it
named before, because the URL is the hash of those bytes."
  (let ((held (cached url)))
    (cond (held (funcall then held))
          (t (setf *outstanding* (+ *outstanding* 1))
             (ask)
             (handler-case
                 (let ((asking (#j:fetch (jsstring url))))
                   ((oget asking "then")
                    (lambda (response) (%answered url response then))
                    (lambda (reason)
                      (declare (ignore reason))
                      (%done nil)
                      (complain (concatenate 'string "could not fetch " url
                                             "; the declaration that named it "
                                             "was dropped rather than drawn "
                                             "as nothing")))))
               (error (e)
                 (%done nil)
                 (complain (concatenate 'string "could not ask for " url ": "
                                        (princ-to-string e)))))))))

(defvar *said* '())

(defun forget-said ()
  (setf *said* '()))

(defun once (key text)
  "Say TEXT the first time KEY goes wrong and never again.

A draw is wrong once and then wrong on every frame after it, and sixty identical
complaints a second buries the one line that mattered under the same line.

LATE IS NOT WRONG, AND NOTHING WAS LATE BEFORE THERE WAS A FETCH. A picture
whose bytes ride HTTP goes up when the fetch lands, so a pass binds one that is
not here YET; while a fetch is outstanding that is a note and KEY is unrecorded.

AND THE WINDOW BEFORE THE FIRST FETCH IS THE SAME WINDOW. Asking whether a fetch
is outstanding was the whole test here and it is not enough: a draw list can
reach a client before the mesh frame that names the URL has, so at that instant
nothing is being fetched and nothing is missing either -- the declaration is
still on the wire. Measured on horror-v2: the opening draw lists land some
milliseconds ahead of fourteen chunk meshes and thirty-eight megabytes, and
every one of them painted a red banner that stayed up for the session while the
geometry arrived behind it and drew perfectly. LGE2/CLIENT/LOADING:DONEP is the
question that was meant: has everything the server announced settled. Until it
has, a name that is not here is late."
  (cond ((or (fetching-p) (not (lge2/client/loading:donep))) (say text))
        ((not (member key *said* :test #'string=))
         (setf *said* (cons key *said*))
         (complain text))))

