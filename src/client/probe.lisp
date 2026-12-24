(defpackage #:lisp-graphics/client/probe
  (:use #:cl #:jscl/ffi)
  (:import-from #:lisp-graphics/client/js #:say #:aget)
  (:import-from #:lisp-graphics/client/net #:send #:connected-p #:*said* #:*said-ms*)
  (:import-from #:lisp-graphics/wire/frame #:absent-p)
  (:import-from #:lisp-graphics/wire/probe #:ping #:pong-stamp #:pong-seq)
  (:documentation "What the page can measure about the connection it is drawing
from, kept where a harness and a person can both read it.

Three series, each a rolling window: the round trip of a PING sent once a
second; the interval between VIEW frames arriving, which is the server's tick
as this page experiences it; and the frames this page drew with no new view
since the last one, which is the number that is felt as a step in the camera.

WINDOW.LGE2STATS IS THE INTERFACE. It is a plain object rewritten once a second
with the summaries, so a harness reads it over the DevTools protocol without
knowing anything about this file, and a person appends ?stats to the URL to see
the same numbers in a corner of the page.")
  (:export #:accept-pong #:note-view #:note-frame #:note-start))
(in-package #:lisp-graphics/client/probe)

(defparameter +every+ 1000.0)
(defparameter +window+ 120)
(defparameter +late+ 25.0
  "Milliseconds between two views past which the gap is counted as late: a tick
and a half, so a view that merely landed on the other side of a frame boundary
is not one.")

(defvar *seq* 0)
(defvar *sent* '())
(defvar *rtts* '())
(defvar *view-at* nil)
(defvar *intervals* '())
(defvar *draws* '())
(defvar *started* nil)
(defvar *fresh* nil)
(defvar *frames* 0)
(defvar *empty* 0)
(defvar *late* 0)
(defvar *all-frames* 0)
(defvar *all-empty* 0)
(defvar *last-ping* nil)
(defvar *last-summary* nil)
(defvar *summary* (new #j:Object))
(defvar *box* nil)

(setf (oget #j:window "lge2stats") *summary*)

(defun %now () ((oget #j:performance "now")))

(defun %keep (x list)
  (let* ((out (cons x list))
         (end (nthcdr (- +window+ 1) out)))
    (when end (setf (cdr end) nil))
    out))

(defun note-view ()
  (let ((now (%now)))
    (when *view-at*
      (let ((gap (- now *view-at*)))
        (setf *intervals* (%keep gap *intervals*))
        (when (> gap +late+) (setf *late* (+ *late* 1)))))
    (setf *view-at* now
          *fresh* t)))

(defun accept-pong (parsed)
  (let* ((seq (pong-seq parsed))
         (sent (assoc seq *sent*))
         (stamp (if sent (cdr sent) (pong-stamp parsed))))
    (setf *sent* (remove seq *sent* :key #'car))
    (unless (absent-p stamp)
      (setf *rtts* (%keep (- (%now) stamp) *rtts*)))))

(defun %ping (now)
  (when (connected-p)
    (setf *seq* (+ *seq* 1)
          *sent* (%keep (cons *seq* now) *sent*))
    (send (ping :stamp (round now) :seq *seq*))))

(defun %sorted (xs)
  (let ((out (new #j:Float64Array (length xs)))
        (i 0))
    (dolist (x xs)
      (setf (oget out i) x)
      (setf i (+ i 1)))
    ((oget out "sort"))
    out))
(defun %median (xs)
  (if (null xs) 0 (aget (%sorted xs) (floor (length xs) 2))))
(defun %p95 (xs)
  (if (null xs) 0 (aget (%sorted xs) (floor (* 19 (length xs)) 20))))
(defun %mean (xs) (if (null xs) 0 (/ (reduce #'+ xs) (length xs))))
(defun %top (xs) (if (null xs) 0 (reduce #'max xs)))

(defun %summarise (now)
  (let ((seconds (/ (- now *last-summary*) 1000.0)))
    (setf (oget *summary* "rtt") (if *rtts* (car *rtts*) 0)
          (oget *summary* "rttMedian") (%median *rtts*)
          (oget *summary* "viewMean") (%mean *intervals*)
          (oget *summary* "viewP95") (%p95 *intervals*)
          (oget *summary* "viewMax") (%top *intervals*)
          (oget *summary* "latePerSecond") (/ *late* seconds)
          (oget *summary* "fps") (/ *frames* seconds)
          (oget *summary* "emptyPerSecond") (/ *empty* seconds)
          (oget *summary* "frames") *all-frames*
          (oget *summary* "empty") *all-empty*
          (oget *summary* "drawMean") (%mean *draws*)
          (oget *summary* "drawP95") (%p95 *draws*)
          (oget *summary* "drawMax") (%top *draws*)
          (oget *summary* "saidPerSecond") (/ *said* seconds)
          (oget *summary* "saidMsPerSecond") (/ *said-ms* seconds))
    (setf *frames* 0 *empty* 0 *late* 0 *last-summary* now
          *said* 0 *said-ms* 0.0)))

(defun %shown-p ()
  (and (search "stats" (clstring (oget #j:window:location "search"))) t))

(defun %box ()
  (or *box*
      (let ((div (#j:document:createElement (jsstring "div"))))
        (setf (oget div "id") (jsstring "stats"))
        (setf (oget (oget div "style") "cssText")
              (jsstring "position:fixed;left:0;bottom:0;font:12px/1.4 monospace;color:#9be;background:rgba(0,0,0,.6);padding:4px 8px;white-space:pre;z-index:10;pointer-events:none"))
        ((oget #j:document:body "appendChild") div)
        (setf *box* div))))

(defun %fixed (x digits)
  (clstring ((oget x "toFixed") digits)))

(defun %show ()
  (let ((s *summary*))
    (setf (oget (%box) "textContent")
          (jsstring
           (concatenate 'string
                        "rtt " (%fixed (oget s "rtt") 0)
                        " med " (%fixed (oget s "rttMedian") 0)
                        " ms | view " (%fixed (oget s "viewMean") 1)
                        " p95 " (%fixed (oget s "viewP95") 1)
                        " max " (%fixed (oget s "viewMax") 1)
                        " ms late/s " (%fixed (oget s "latePerSecond") 1)
                        " | fps " (%fixed (oget s "fps") 0)
                        " empty/s " (%fixed (oget s "emptyPerSecond") 1)
                        " | draw " (%fixed (oget s "drawMean") 1)
                        " p95 " (%fixed (oget s "drawP95") 1)
                        " ms | said " (%fixed (oget s "saidPerSecond") 0)
                        "/s " (%fixed (oget s "saidMsPerSecond") 0) " ms/s")))))

(defun note-start ()
  (setf *started* (%now)))
(defun note-frame (now)
  (setf *draws* (%keep (- (%now) (or *started* now)) *draws*))
  (setf *frames* (+ *frames* 1)
        *all-frames* (+ *all-frames* 1))
  (when (and *view-at* (not *fresh*))
    (setf *empty* (+ *empty* 1)
          *all-empty* (+ *all-empty* 1)))
  (setf *fresh* nil)
  (when (null *last-summary*)
    (setf *last-summary* now *last-ping* now))
  (when (>= (- now *last-ping*) +every+)
    (setf *last-ping* now)
    (%ping now))
  (when (>= (- now *last-summary*) +every+)
    (%summarise now)
    (when (%shown-p) (%show))))
