(defpackage #:lge2/game/looks
  (:use #:cl)
  (:local-nicknames (#:d #:lge2/data)
                    (#:sock #:lge2/serve/socket)
                    (#:wire-view #:lge2/wire/view))
  (:documentation "The last LOOK each client sent, by its sequence number, so a
game can tell a page which of its looks the view it is drawing already holds.")
  (:export #:acked #:note-look #:forget-acked))
(in-package #:lge2/game/looks)

(defvar *acked* (d:table)
  "Client id to the sequence of the last LOOK it sent that this image has seen.

RECORDED AS THE FRAME IS HANDED TO THE GAME AND NOT AS THE GAME APPLIES IT. A
look the game declined -- a menu was open, the lock had just gone -- is still a
look the server has seen, and a page reconciling against this number drops the
guess it made for that look, which is the correction it is owed.")

(defun acked (id)
  (or (d:at (d:all *acked*) id) 0))

(defun note-look (id frame)
  (let ((seq (wire-view:look-seq frame)))
    (when seq (d:keep! *acked* id seq))))

(defun forget-acked ()
  (let ((here (sock:ids)))
    (dolist (id (d:keys (d:all *acked*)))
      (unless (member id here :test #'equal) (d:drop! *acked* id)))))
