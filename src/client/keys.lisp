(defpackage #:lisp-graphics/client/keys
  (:use #:cl #:jscl/ffi)
  (:import-from #:lisp-graphics/client/js #:say #:aget #:alen)
  (:import-from #:lisp-graphics/client/net #:send)
  (:import-from #:lisp-graphics/client/audio #:unlock-audio)
  (:import-from #:lisp-graphics/wire/frame #:absent-p)
  (:import-from #:lisp-graphics/wire/scene #:act)
  (:import-from #:lisp-graphics/wire/keymap #:keymap-name #:keymap-keys)
  (:export #:*held* #:*down* #:held #:keymap-of #:action-of #:held-p
           #:hold #:let-go #:accept-keymap
           #:virtual-action #:send-key #:release-virtual))
(in-package #:lisp-graphics/client/keys)

(defvar *held* '())
(defvar *bindings* (new #j:Object)
  "Code to action, as a plain object, so that resolving a key is a property read.

An object and not an alist because this is asked on every keydown and keyup and
walked by nothing. What is stored is CL strings on both sides, which is what
makes the STRINGP guard in ACTION-OF able to tell a binding from a property the
prototype answered.")

(defvar *down* (new #j:Object)
  "Action to how many keys bound to it are held, as a plain object.

A COUNT AND NOT A FLAG, because more than one key may name one action: with a
flag, letting go of the arrow while WASD is still down would say forward had
stopped. The count is what makes HELD-P a lookup.")

(defvar *keymap* ""
  "The name of the map now held, so a page can say which one it is holding.")

(defvar *virtual-held* nil)
(defun %virtual-key (code down)
  (let* ((old (assoc code *virtual-held* :test #'equal))
         (action (if old (cdr old) (action-of code))))
    (when (if down (not old) old)
      (if down
          (progn (push (cons code action) *virtual-held*)
                 (when action (setf (oget *down* action) (1+ (%count action)))))
          (progn (setf *virtual-held* (remove code *virtual-held* :key #'car :test #'equal))
                 (when action (setf (oget *down* action) (max 0 (1- (%count action)))))))
      (send (act :name (if action (concatenate 'string "touch:" code) code)
                 :action action :down down :x 0.0 :y 0.0)))))

(defun release-virtual ()
  (dolist (entry (copy-list *virtual-held*)) (%virtual-key (car entry) nil)))

(defun %code-for (action)
  (let ((keys (#j:Object:keys *bindings*)))
    (dotimes (i (alen keys))
      (let ((code (clstring (aget keys i))))
        (when (equal (action-of code) action)
          (return code))))))

(defun virtual-action (action down)
  (unlock-audio)
  (let ((code (%code-for action)))
    (when code (%virtual-key code down))))

(defun send-key (code down)
  (unlock-audio)
  (send (act :name code :action (action-of code) :down down :x 0.0 :y 0.0)))


(defun held () *held*)
(defun keymap-of () *keymap*)
(defun action-of (code)
  "What CODE is bound to in the map now held, or NIL for a key nobody bound.

STRINGP AND NOT MERELY PRESENT. A plain object answers its prototype for a name
like toString, so a key that happened to be spelled that way would resolve to a
function and be sent as one. What was stored is a string and nothing else is."
  (let ((found (oget *bindings* code)))
    (if (stringp found) found nil)))

(defun %count (action)
  (let ((n (oget *down* action)))
    (if (numberp n) n 0)))

(defun held-p (action)
  "Whether any key bound to ACTION is held.

One property read, whatever is on the keyboard. This is the question a game's
own prediction asks several times a frame, and the answer is a number that was
kept up to date at the two moments a key changed rather than recomputed here."
  (plusp (%count action)))

(defun hold (code)
  "Count CODE as held and answer what it means, or NIL if it means nothing."
  (let ((action (action-of code)))
    (when action
      (setf (oget *down* action) (+ 1 (%count action))))
    action))

(defun let-go (code)
  "Stop counting CODE as held and answer what it meant.

Floored at zero rather than trusted. A keyup can arrive for a key this page
never saw go down -- pressed before the tab had focus, or released after a
rebind changed what it counts towards -- and a count below zero would leave an
action held forever."
  (let ((action (action-of code)))
    (when action
      (setf (oget *down* action) (max 0 (- (%count action) 1))))
    action))

(defun %recount ()
  "Count the held keys again, under whatever map has just arrived.

O(keys held) and it runs once per rebinding, which is the trade HELD-P is
making. Counting under the old map is the alternative and it is wrong twice
over: an action that lost its key would stay held until that key was pressed and
released again, and an action that gained one would not be held by a key that is
down at this moment."
  (setf *down* (new #j:Object))
  (dolist (code *held*)
    (hold code)))

(defun accept-keymap (parsed)
  "Take the whole map the server is shipping and resolve by it from now on.

The map arrives whole and replaces whatever was held, because a client holding
half a table has no way to know that is what it holds. An empty map is a legal
map and means every key is unbound, which is what a game with no controls has."
  (release-virtual)
  (let ((bindings (new #j:Object))
        (keys (keymap-keys parsed)))
    (unless (absent-p keys)
      (dotimes (i (alen keys))
        (let ((entry (aget keys i)))
          (setf (oget bindings (clstring (oget entry "key")))
                (clstring (oget entry "action"))))))
    (setf *bindings* bindings
          *keymap* (or (keymap-name parsed) ""))
    (%recount)
    (say (concatenate 'string "keymap " *keymap*)))
  *keymap*)
