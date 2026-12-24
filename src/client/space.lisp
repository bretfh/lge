(defpackage #:lisp-graphics/client/space
  (:use #:cl #:jscl/ffi)
  (:import-from #:lisp-graphics/client/js #:say #:+true+)
  (:import-from #:lisp-graphics/wire/space #:space-name #:space-url #:space-wet
                #:space-fade #:space-stop)
  (:import-from #:lisp-graphics/client/audio #:context #:ramp #:pin #:said
                #:buffer-of #:want-clip #:send #:master #:on-decode)
  (:documentation "The room everything is heard in: a convolver per acoustic
place, fed from the one reverberation send.

Everything else in this client describes the straight line from a source to an
ear. A room is what did not travel along it, and dry, a forty metre corridor is
indistinguishable from an open field.

A CONVOLVER PER SPACE AND NOT ONE WHOSE BUFFER IS SWAPPED. Replacing the buffer
as a player crosses a threshold cuts the tail of the room they were in. Two
convolvers with two wet gains is the same arithmetic spread over the walk.")
  (:export #:accept-space #:stop-spaces #:spaces-sounding))
(in-package #:lisp-graphics/client/space)

(defvar *spaces* '()
  "Space name to (name url convolver wet).")

(defvar *wanted* '()
  "Space name to the whole SPACE frame, for one whose response has not decoded.")

(defun %held (name) (assoc name *spaces* :test #'string=))
(defun %url (h) (nth 1 h))
(defun %convolver (h) (nth 2 h))
(defun %wet (h) (nth 3 h))

(defun spaces-sounding () (length *spaces*))

(defun %turn (held parsed)
  "Take this space to the wet level the frame asks for, over its fade."
  (let ((wanted (space-wet parsed))
        (fade (space-fade parsed)))
    (ramp (oget (%wet held) "gain")
          (if (null wanted) 0.0 (max 0.0 wanted))
          (if (or (null fade) (< fade 0.0)) 0.0 fade))
    held))

(defun %start (parsed url)
  "Build a convolver for this space and bring its wet level up from nought. A
convolver switched on at its final level dumps a whole impulse response into
the mix in one block."
  (let* ((held (context))
         (convolver ((oget held "createConvolver")))
         (wet ((oget held "createGain"))))
    (setf (oget convolver "buffer") (buffer-of url)
          (oget convolver "normalize") +true+)
    (pin (oget wet "gain") 0.0)
    ((oget (send) "connect") convolver)
    ((oget convolver "connect") wet)
    ((oget wet "connect") (master))
    (let ((row (list (space-name parsed) url convolver wet)))
      (setf *spaces* (cons row (remove (space-name parsed) *spaces*
                                       :key #'car :test #'string=)))
      (%turn row parsed)
      row)))

(defun %stop (name &optional fade)
  "Fade a space out and take its convolver off the graph. Disconnected and not
merely silenced: a convolver at nought wet is still the most expensive node in
the graph doing arithmetic nobody will hear."
  (let ((held (%held name))
        (seconds (if (or (null fade) (< fade 0.0)) 0.0 fade)))
    (unless (null held)
      (handler-case
          (progn (ramp (oget (%wet held) "gain") 0.0 seconds)
                 (#j:setTimeout
                  (lambda ()
                    (handler-case
                        (progn ((oget (%convolver held) "disconnect"))
                               ((oget (%wet held) "disconnect")))
                      (error () nil)))
                  (* 1000.0 (+ seconds 0.05))))
        (error (e) (say (concatenate 'string "audio: stopping space " name
                                     ": " (said e)))))
      (setf *spaces* (remove name *spaces* :key #'car :test #'string=)))
    (setf *wanted* (remove name *wanted* :key #'car :test #'string=))
    name))

(defun accept-space (parsed)
  "One space's whole state: what the room does to a sound, and how much of it is
being heard. The four cases ACCEPT-EMIT has, for the same reason."
  (let ((name (space-name parsed))
        (url (space-url parsed)))
    (cond ((null name) nil)
          ((space-stop parsed) (%stop name (space-fade parsed)))
          ((null url)
           (say (concatenate 'string "audio: space " name
                             " carries no impulse response"))
           nil)
          ((null (context)) nil)
          (t
           (let ((held (%held name)))
             (cond
               ((and held (string= url (%url held))) (%turn held parsed))
               (t
                (unless (null held) (%stop name (space-fade parsed)))
                (cond ((null (buffer-of url))
                       (want-clip url)
                       (setf *wanted*
                             (cons (cons name parsed)
                                   (remove name *wanted*
                                           :key #'car :test #'string=)))
                       nil)
                      (t (%start parsed url))))))))))

(defun stop-spaces ()
  "Take every room down. A game leaving a world, or a teardown."
  (dolist (held *spaces*) (%stop (first held) 0.0))
  (setf *spaces* '() *wanted* '())
  nil)

(defun %decoded (url)
  (dolist (want (copy-list *wanted*))
    (let ((parsed (cdr want)))
      (when (string= url (space-url parsed))
        (setf *wanted* (remove (car want) *wanted*
                               :key #'car :test #'string=))
        (accept-space parsed)))))

(on-decode :spaces #'%decoded)
