(defpackage #:lisp-graphics/client/lock
  (:use #:cl #:jscl/ffi)
  (:import-from #:lisp-graphics/client/js #:+true+ #:say)
  (:import-from #:lisp-graphics/wire/frame #:absent-p)
  (:export #:*target* #:*inhibit-lock* #:ask-for-lock #:locked-p))
(in-package #:lisp-graphics/client/lock)

(defvar *target* nil)
(defvar *inhibit-lock* nil "A loose mouse declaration keeps the native cursor available.")

(defun %lock-options ()
  (let ((options (new #j:Object)))
    (setf (oget options "unadjustedMovement") +true+)
    options))

(defun %settle (asking on-fail)
  "Give a lock request its rejection arm, and answer whether there was one to
give.

A REQUEST THAT FAILS DOES SO AS A REJECTED PROMISE AND NOT AS A THROW, which is
the whole of the bug this replaces. requestPointerLock called WITH an options
argument answers a promise; a browser that will not honour the options rejects
it, and a rejected promise is not a CL condition, so the HANDLER-CASE that used
to guard this saw nothing and the fallback under it never ran once. The symptom
is a page that quietly never locks: the deltas are thrown away, the real cursor
stays loose over the canvas, and every drag on it is the browser's own. See
LISP-GRAPHICS/CLIENT/ASSET, which says the same thing at length about fetch.

WHERE IT BITES IS macOS, because unadjustedMovement is the option being asked
for and Chrome there is where it is not answered. Everywhere else the first
request succeeds and none of this is reached.

NIL FOR A BROWSER THAT ANSWERED NOTHING AT ALL. The one-argument call and older
engines return undefined rather than a promise, and a caller has to be able to
tell that apart from a promise it has just armed."
  (if (absent-p asking)
      nil
      (progn ((oget asking "then")
              (lambda (ok) (declare (ignore ok)) nil)
              (lambda (reason)
                (declare (ignore reason))
                (funcall on-fail)))
             t)))

(defun %plain-lock ()
  "Ask for the lock without asking for anything else with it.

A NOTE AND NOT A FAULT WHEN THIS ONE FAILS TOO. A browser refuses a lock for
reasons that are nobody's mistake -- a document that is not focused, and the
seconds Chrome makes a page wait after a player pressed Escape -- and a red
banner over the picture for either of those would be the page shouting about
working correctly."
  (handler-case
      (%settle ((oget *target* "requestPointerLock"))
               (lambda () (say "the browser would not give up the pointer")))
    (error () nil)))

(defun ask-for-lock ()
  "Take the mouse, with raw counts if the browser will and without if it will
not."
  (when *inhibit-lock* (return-from ask-for-lock nil))
  (handler-case
      (%settle ((oget *target* "requestPointerLock") (%lock-options))
               #'%plain-lock)
    (error () (%plain-lock))))

(defun locked-p ()
  (eq (oget #j:document "pointerLockElement") *target*))
