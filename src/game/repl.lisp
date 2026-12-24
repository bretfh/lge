(defpackage #:lisp-graphics/game/repl
  (:use #:cl)
  (:local-nicknames (#:d #:lisp-graphics/data)
                    (#:sock #:lisp-graphics/serve/socket)
                    (#:relay #:lisp-graphics/serve/relay)
                    (#:wire #:lisp-graphics/wire/repl))
  (:documentation "A verb for running a form in the other image.

    (! (lisp-graphics/client/render:graph-p))  =>  \"T\"

Trial has one image and still found this worth having. This engine has two and
had no way at all: the game's REPL could redefine a shader, a mesh or a number
and watch it land, and could not ask the renderer a single question. Now it can,
over the socket that is already open, with no relay and no second connection.

WHAT ! SENDS IS TEXT, AND PRINTING IT IS THE WHOLE PROBLEM. PRINC-TO-STRING on a
form holding a string gives the browser characters with no quotes around them; on
a character it gives the character; and on a symbol from a package this image has
and the browser has not it gives a name whose prefix JSCL's reader will refuse.
PRINTED is deliberate about all three and says so.

THE SERVER CANNOT NAME EVERY CLIENT SYMBOL. src/client/ is cross-compiled and
never loaded here, so LISP-GRAPHICS/CLIENT/RENDER does not exist as a package in this
image and SBCL's own reader signals on the form before ! ever sees it. That is
why the function behind the macro takes TEXT: ASK of a string reaches a symbol
the macro cannot spell. The macro is for forms this image can read, which is
most of them.

REGISTERED HERE AND NOT IN THE INBOUND LIST. src/game/serve.lisp names the frames
every game answers through ACT; SAID is answered by this file and by nobody else,
so it takes its own SOCK:ON at load time, which is the door that file's docstring
holds open.")
  (:export #:! #:ask #:tell #:printed #:*patience* #:screenshot #:*shot-patience*))
(in-package #:lisp-graphics/game/repl)

(defvar *patience* 0.5
  "Seconds ASK waits for an answer before giving up on one.

Short on purpose. A round trip to a page on the same machine is a millisecond or
two, so half a second is three hundred times the honest cost and still short
enough that a REPL that asked a page which is not listening gets its prompt back
rather than appearing to hang.")

(defvar *ids* (d:box 0)
  "The last id handed out. Never reused within an image, which is what lets a
late answer be recognised as late rather than as the next question's.")

(defvar *pending* (d:table)
  "Id to the box collecting that question's answers. An id with nothing here is
an id nobody is waiting for any more, and %SAID drops what it finds for one.")

(defun %next ()
  (d:swap! *ids* #'1+))

(defun %sendable (x)
  "Signal unless X is something JSCL's reader will read back as itself.

Two of these are silent rather than loud, which is why the check is here and not
left to the browser. A RATIO prints as 1/3, JSCL's reader tries an integer, tries
a float, and falls through to interning a SYMBOL called 1/3 -- the form arrives,
evaluates, and means something else. Anything with no read syntax at all prints
as #<...> and comes back as a reader error from the wrong image, naming a stream
position rather than the form the author typed."
  (cond ((consp x) (%sendable (car x)) (%sendable (cdr x)) x)
        ((or (symbolp x) (stringp x) (characterp x) (integerp x) (floatp x)) x)
        ((vectorp x) (map nil #'%sendable x) x)
        (t (error "~s is a ~a, which the browser's reader has no syntax for, so ~
                   the form cannot be sent"
                  x (type-of x)))))

(defun printed (form)
  "FORM as text JSCL's reader will accept, and nothing evaluated on the way.

*PRINT-ESCAPE* IS T AND *PRINT-READABLY* IS NIL, WHICH IS NOT THE OBVIOUS CHOICE.
Escaping is what puts the quotes back round a string and the #\\ back in front of
a character, and PRINC-TO-STRING gives neither. Readably is the stronger
promise and here it is the wrong one: under it SBCL prints #\\a as
#\\LATIN_SMALL_LETTER_A, and JSCL's reader knows three character names --
space, tab and newline -- and takes the first letter of anything else, so a
readable print of a character arrives in the browser as #\\L. %SENDABLE covers
what readably was going to catch, and covers it with a better message.

*PRINT-CASE* IS :DOWNCASE and it is decorative on the way out: JSCL's reader
upcases an unescaped token, so case cannot change which symbol arrives. It is
here because the form is also what a person reads in the browser's console when
the answer comes back wrong. The other direction is the one that bites, and
src/client/slynk.lisp:16 is where that is written down.

*PACKAGE* IS CL-USER, so every symbol that is not a CL symbol goes out fully
qualified. Printing in the caller's package would send FOO and let the browser
intern it wherever its own *PACKAGE* happened to point, which is a different
symbol that reads the same and fails much later."
  (%sendable form)
  (let ((*print-readably* nil)
        (*print-escape* t)
        (*print-case* :downcase)
        (*print-pretty* nil)
        (*print-circle* nil)
        (*print-length* nil)
        (*print-level* nil)
        (*print-base* 10)
        (*print-radix* nil)
        (*package* (find-package "COMMON-LISP-USER")))
    (prin1-to-string form)))

(defun %send (id text)
  (sock:broadcast (wire:evaluate :id id :form text)))

(defun tell (text)
  "Send TEXT to every client and do not wait. Answers the id it went out under.

Nothing is registered against that id, so an answer to it is dropped where it
lands. For a form whose point is its effect."
  (let ((id (%next)))
    (%send id text)
    id))

(defun %said (from parsed)
  "One client's answer, filed under the question it answers.

An id nothing is waiting for is dropped without a word. That is the ordinary
case and not an error: a page that took longer than *PATIENCE* still answers,
and the answer arriving after the asking REPL gave up is exactly what the id is
here to notice."
  (let ((box (d:at (d:all *pending*) (wire:said-id parsed))))
    (when box
      (d:swap! box
               (lambda (all)
                 (append all (list (list from
                                         (wire:said-value parsed)
                                         (wire:said-bad parsed)))))))
    (and box t)))

(defun %await (box wanted patience)
  (let ((due (+ (get-internal-real-time)
                (round (* patience internal-time-units-per-second)))))
    (loop :until (or (>= (length (d:held box)) wanted)
                     (> (get-internal-real-time) due))
          :do (sleep 0.002))
    (d:held box)))

(defun ask (text &key (patience *patience*))
  "Send TEXT to clients that have drawn a frame and wait for their replies.

Two values. The first is the value string from the first client to answer, which
is what a REPL wanted; the second is every answer, as a list of (session-id value
bad) in the order they arrived. BAD says that value is a condition the browser
printed rather than a result.

WITH SEVERAL CLIENTS ANSWERING the first value is whichever page was quickest,
which is not a page you chose. The second value is there so that is visible
rather than assumed: one entry means one page answered, three mean three did and
the first value is one of three. Waiting stops as soon as every client that was
ready to draw when the frame went out has answered, so the usual single page costs a
round trip and not *PATIENCE*.

ON TIMEOUT the first value is :SILENCE and the second is the empty list, or
whatever partial set did arrive. It does not signal and it does not hang: a page
that is wedged, a page whose bundle predates the EVALUATE frame, and no page at
all are the same answer here, and a REPL gets its prompt back either way. Asking
with nothing connected answers :SILENCE at once rather than sleeping through the
whole timeout."
  (let ((asked (count-if #'sock:drawing-p (sock:ids))))
    (if (zerop asked)
        (values :silence '())
        (let ((id (%next))
              (box (d:box '())))
          (d:keep! *pending* id box)
          (unwind-protect
               (progn (%send id text)
                      (let ((all (%await box asked patience)))
                        (if all
                            (values (second (first all)) all)
                            (values :silence '()))))
            (d:drop! *pending* id))))))

(defmacro ! (&body body)
  "Run BODY in the browser and answer what it evaluated to, as ASK does.

The form is not evaluated here. It is printed by PRINTED and sent, so what runs
is the text of what was typed, read and evaluated by the browser's own reader in
the browser's own image. Several forms are wrapped in a PROGN, so the answer is
the last one's value.

    (! (+ 1 2))                            =>  \"3\"
    (! (lisp-graphics/wire/render:draws-count f))   =>  a symbol this image also has

A symbol only the browser has cannot be written here at all, because SBCL reads
this form before the macro runs and has no such package. (ASK \"(...)\") is the
way to reach one."
  `(ask (printed ',(if (rest body) (cons 'progn body) (first body)))))

(defvar *shot-patience* 5.0)

(defparameter +b64-alphabet+
  "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/")

(defun %b64-decode (s)
  (let ((out (make-array (* 3 (ceiling (length s) 4))
                         :element-type '(unsigned-byte 8)
                         :fill-pointer 0)))
    (loop :for i :from 0 :below (length s) :by 4
          :for c0 := (position (char s i) +b64-alphabet+)
          :for c1 := (position (char s (+ i 1)) +b64-alphabet+)
          :for ch2 := (char s (+ i 2))
          :for ch3 := (char s (+ i 3))
          :for c2 := (and (char/= ch2 #\=) (position ch2 +b64-alphabet+))
          :for c3 := (and (char/= ch3 #\=) (position ch3 +b64-alphabet+))
          :do (vector-push (logand #xff (logior (ash c0 2) (ash c1 -4))) out)
              (when c2
                (vector-push (logand #xff (logior (ash (logand c1 #xf) 4) (ash c2 -2))) out))
              (when c3
                (vector-push (logand #xff (logior (ash (logand c2 #x3) 6) c3)) out)))
    out))

(defun screenshot (&key path (patience *shot-patience*))
  "Ask a connected game client for a PNG, write it to PATH and return its absolute filename.
By default use a timestamped file under output/shots/. An existing file at PATH is replaced.
Signal an error if no reply arrives within PATIENCE seconds or the reply is invalid."
  (let ((reply (ask "(lisp-graphics/client/snapshot:png)" :patience patience)))
    (when (eq reply :silence)
      (error "screenshot: no client answered within ~,1fs" patience))
    (let ((url (let ((*read-eval* nil)) (read-from-string reply))))
      (cond
        ((or (not (stringp url)) (< (length url) 22)
             (string/= url "data:image/png;base64," :end1 22))
         (error "screenshot: not a PNG data URL: ~a"
                (subseq reply 0 (min 60 (length reply)))))
        (t
         (let* ((bytes (%b64-decode (subseq url 22)))
                (out (or path (format nil "output/shots/~d.png" (get-universal-time)))))
           (ensure-directories-exist out)
           (with-open-file (o out :direction :output :element-type '(unsigned-byte 8)
                                  :if-exists :supersede)
             (write-sequence bytes o))
           (namestring (truename out))))))))

(defun %relay-moved (upp)
  "Tell every page that is already open that the relay came up or went.

RELAY:START calls this through RELAY:*ANNOUNCE*, and the direction is inverted
because src/serve/ is loaded before src/game/ and cannot name this package. What
it buys is that a page which asked for the relay at load time, was told there was
none, and does not ask again, still gets its SLY connection the moment somebody
starts one -- without a reload, over the socket it already holds. Which is the
verb above, doing the job it was written for."
  (when sock:*server*
    (tell (if upp
              "(lisp-graphics/client/slynk:connect)"
              "(lisp-graphics/client/slynk:drop)"))))

(setf relay:*announce* #'%relay-moved)

(sock:on "said" #'%said)
