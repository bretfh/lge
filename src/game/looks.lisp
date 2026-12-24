(defpackage #:lisp-graphics/game/looks
  (:use #:cl)
  (:local-nicknames (#:d #:lisp-graphics/data)
                    (#:sock #:lisp-graphics/serve/socket)
                    (#:wire-view #:lisp-graphics/wire/view)
                    (#:wire-scene #:lisp-graphics/wire/scene))
  (:documentation "The last LOOK each client sent, by its sequence number, so a
game can tell a page which of its looks the view it is drawing already holds.")
  (:export #:acked #:note-look #:forget-acked #:acked-act #:note-act))
(in-package #:lisp-graphics/game/looks)

(defvar *acked* (d:table)
  "Client id to the sequence of the last LOOK it sent that this image has seen.

RECORDED AS THE FRAME IS HANDED TO THE GAME AND NOT AS THE GAME APPLIES IT. A
look the game declined -- a menu was open, the lock had just gone -- is still a
look the server has seen, and a page reconciling against this number drops the
guess it made for that look, which is the correction it is owed.")

(defun acked (id)
  "Return the last look sequence received from ID, or zero before the first look."
  (or (d:at (d:all *acked*) id) 0))

(defun note-look (id frame)
  "Record the sequence number of a look frame received from ID when present."
  (let ((seq (wire-view:look-seq frame)))
    (when seq (d:keep! *acked* id seq))))

(defvar *acted* (d:table))

(defun acked-act (id)
  "Return the last action sequence received from ID, or zero before the first action."
  (or (d:at (d:all *acted*) id) 0))

(defun note-act (id frame)
  "Record the sequence number of an action frame received from ID when present."
  (let ((seq (wire-scene:act-seq frame)))
    (when seq (d:keep! *acted* id seq))))

(defun forget-acked (&optional id)
  "Release one departed viewer, or sweep all disconnected viewers when ID is omitted."
  (if id
      (progn (d:drop! *acked* id) (d:drop! *acted* id))
      (let ((here (sock:ids)))
        (dolist (table (list *acked* *acted*))
          (dolist (key (d:keys (d:all table)))
            (unless (member key here :test #'equal) (d:drop! table key)))))))
