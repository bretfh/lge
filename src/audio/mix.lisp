(defpackage #:lisp-graphics/audio/mix
  (:use #:cl)
  (:local-nicknames (#:d #:lisp-graphics/data)
                    (#:sound #:lisp-graphics/audio/sound)
                    (#:wire #:lisp-graphics/wire/sound))
  (:documentation "How loud each bus is, and the master over all of them.

THE PLAYER'S MIX, WHICH THE CLIENT COULD ALREADY HOLD AND NOTHING COULD SET.
LISP-GRAPHICS/CLIENT/AUDIO has had SET-BUS and SET-MASTER since it was written and there
was no frame that reached either, so a game could declare four buses and offer
no way to turn any of them down -- which is not a missing convenience, it is a
game with no volume control.

HELD HERE AND RESENT IN THE GREETING, because it is a state like every other
declaration in this tree: a player who turned the ambience down and reloaded
should not be met by the mix they had already rejected.")
  (:export #:level #:master #:levels #:frames #:reset))
(in-package #:lisp-graphics/audio/mix)

(defvar *levels* (d:table))
(defvar *master* 1.0)

(defun %share (what share)
  (unless (and (realp share) (<= 0 share))
    (error "~a is being set to ~s; a level is a multiplier from nought up"
           what share))
  (float share 1.0))

(defun level (bus)
  (or (d:at (d:all *levels*) bus) 1.0))

(defun (setf level) (share bus)
  (unless (member bus sound:+buses+ :test #'equal)
    (error "there is no bus called ~s; it must be one of ~{~a~^ ~}"
           bus sound:+buses+))
  (d:keep! *levels* bus (%share bus share))
  share)

(defun master () *master*)

(defun (setf master) (share)
  (setf *master* (%share "the master" share)))

(defun levels ()
  (loop :for bus :in sound:+buses+ :collect (cons bus (level bus))))

(defun reset ()
  (d:clear! *levels*)
  (setf *master* 1.0))

(defun frames ()
  "One frame per bus plus the master, under the keys they land in."
  (cons (cons (wire:mix-key "master")
              (wire:mix :bus "master" :gain *master*))
        (loop :for (bus . share) :in (levels)
              :collect (cons (wire:mix-key bus)
                             (wire:mix :bus bus :gain share)))))
