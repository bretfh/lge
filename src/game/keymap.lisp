(defpackage #:lisp-graphics/game/keymap
  (:use #:cl)
  (:local-nicknames (#:d #:lisp-graphics/data)
                    (#:registry #:lisp-graphics/gl/registry)
                    (#:wire #:lisp-graphics/wire/keymap))
  (:documentation "Which key means what, declared in the image and sent as a
frame.

A GAME NAMES ACTIONS AND NEVER KEYS. Before this file the vocabulary of input
was two frames and nothing else: LOOK carried pointer deltas and ACT carried a
raw event.code, so every game in this tree wrote its own (STRING= NAME \"KeyW\")
and rebinding was editing the game. horror-lge solved it once and this is the
same solution: the map lives in the image, the client is handed code-to-action
pairs, and a rebind is a redefinition and a resend. The browser never learns a
new key -- it is told one.

A KEY IS AN event.code AND NOT A CHARACTER. \"KeyW\" is a position on the
keyboard and \"w\" is what happens to be printed on it, so a code survives a
layout change and a character does not. A key one character long is refused
outright, because there is no such event.code and a game that wrote one would
find that key simply never fires.

AN ACTION IS A KEYWORD THE GAME CHOSE AND THE ENGINE HAS NO LIST OF THEM. There
is no :FORWARD in this file and there will not be one: what a game does with a
key is the game's, exactly as what it draws is. What is checked here is the
shape of a binding and the one way a map can be quietly wrong, which is a key
bound twice.

MORE THAN ONE KEY MAY NAME ONE ACTION AND THAT IS THE POINT OF THE PLURAL. The
arrow keys beside WASD, a second crouch under a thumb, a numeric keypad for a
left hand -- all of them are the same action reached from another position, and
a table that could not say so would make an author declare two actions and then
write them both out at every use. The reverse is refused: a key bound to two
actions is not a choice the client can make, it is whichever of the two its
walk reached last, so it is an error at declaration naming both.

THE CURRENT MAP IS ONE AND THE ENGINE SHIPS IT. A game declares as many maps as
it likes -- WASD and ESDF, or one per control scheme it offers -- and says which
one is live. Switching is USE, which notifies, so the browser of a player who
just picked another scheme is rebound without reconnecting.

AND A PLAYER MAY HAVE THEIR OWN. Which keys walk is a fact about the hands on
the keyboard and not about the game, so USE takes an owner: a map used for one
client is that client's over the current one, and every other client goes on
holding the game's. CURRENT and FRAME take the same owner and answer for that
viewer.")
  (:export #:bind-actions #:keymap #:defkeymap #:keymaps #:named #:forget #:forget-owner
           #:name #:bindings #:payload
           #:action-of #:keys-of #:actions
           #:current #:use #:frame #:frames
           #:action #:action-name #:+none+))
(in-package #:lisp-graphics/game/keymap)

(defvar *keymaps* (d:table))

(defvar *current* (d:box nil)
  "The name of the map clients are given, or NIL for none.

A box and not a plain variable, because the tick thread declares and the socket
thread sends, and a name half written is a name nothing answers to.")

(defvar *owned* (d:table)
  "Owner to the name of the map that owner is given instead of the current one.")

(defparameter +none+ ""
  "The name the frame carries when no map is current.

A CLIENT ALWAYS HOLDS A MAP AND SOMETIMES IT IS EMPTY. The alternative -- no
frame at all when there is nothing current -- would leave a browser resolving
keys by a map this image has already forgotten, which is the exact staleness
the registry exists to end. An empty map is a browser where every key is
unbound, which is a game with no controls and says so.")

(defclass keymap ()
  ((name :initarg :name :reader name)
   (bindings :initarg :bindings :reader bindings)
   (payload :initarg :payload :reader payload))
  (:documentation "One named set of bindings, with the frame that carries it
already built.

BINDINGS IS A LIST OF (KEY . ACTION) IN DECLARATION ORDER and it is a list
rather than a table on purpose: it is walked whole to build the frame, it is
small enough that a lookup over it costs nothing on this side, and the order is
what a rebinding screen shows a player.

PAYLOAD IS THE ENCODED FRAME AND IT IS BUILT ONCE, HERE, as a texture's is. It
is a few hundred bytes and a texture's is capped at sixty-four kilobytes, so
saving the encoding is not the reason here; the reason is the other one: a resend must not be able to disagree with what was checked,
and a frame assembled at send time is assembled from slots that could have been
written to since."))
(setf (documentation 'name 'function) "Return the registered name of this keymap."
      (documentation 'bindings 'function) "Return the key and action pairs in declaration order. Use KEYMAP to replace the bindings."
      (documentation 'payload 'function) "Return the pre-encoded frame sent to a viewer using this keymap.")

(defmethod print-object ((map keymap) stream)
  (print-unreadable-object (map stream :type t)
    (format stream "~a ~d binding~:p~@[ current~]"
            (name map) (length (bindings map))
            (equal (name map) (d:held *current*)))))

(defun named (name)
  "Find a registered keymap by name, or return NIL."
  (d:at (d:all *keymaps*) name))

(defun keymaps ()
  "List the registered keymaps sorted by name."
  (sort (d:vals (d:all *keymaps*)) #'string< :key #'name))

(defun action-name (action)
  "The string ACTION travels as. A keyword is a symbol in a package and the wire
carries neither, so what crosses is the name in lower case."
  (string-downcase (symbol-name action)))

(defun action (name)
  "The action NAME stands for, or NIL if nothing was ever declared under it.

FIND-SYMBOL AND NOT INTERN. This reads a string a client sent, and a client is
allowed to be wrong or hostile: interning would let anything on the far end of
the socket grow this image's keyword package a symbol at a time. Every action a
game declared is already interned by the DEFKEYMAP that named it, so what
find-symbol cannot answer is exactly what nobody bound."
  (and (stringp name)
       (plusp (length name))
       (values (find-symbol (string-upcase name) '#:keyword))))

(defun %map (map)
  (if (stringp map) (named map) map))

(defun action-of (map key)
  "What KEY is bound to in MAP, or NIL for a key nobody bound.

NIL AND NOT AN ERROR. Every key on the keyboard that a game did not think about
arrives here eventually -- a player reaching for a screenshot key, a browser
sending F5, somebody leaning on the space bar -- and a table that raised on one
would raise inside a socket handler for a key that means nothing."
  (let ((found (%map map)))
    (and found (cdr (assoc key (bindings found) :test #'equal)))))

(defun keys-of (map action)
  "Every key bound to ACTION in MAP, in declaration order.

The plural is the point: what a rebinding screen puts beside an action, and
what a game asks when it wants to draw the key a hint should name."
  (let ((found (%map map)))
    (and found
         (loop :for (key . bound) :in (bindings found)
               :when (eq bound action) :collect key))))

(defun actions (map)
  "Every action MAP names, once each, in the order they were first bound."
  (let ((found (%map map))
        (out '()))
    (when found
      (loop :for pair :in (bindings found)
            :do (pushnew (cdr pair) out)))
    (nreverse out)))

(defun %pair (name binding)
  "One declared binding as (KEY . ACTION), whatever shape it was written in.

Both ways of writing a pair are taken, because both are natural: DEFKEYMAP
quotes its body, so a binding written there is the list (\"KeyW\" :FORWARD),
and a list built by a program that is rebinding at run time is the cons
(\"KeyW\" . :FORWARD). Refusing one of the two would be a rule about
punctuation."
  (unless (consp binding)
    (error "keymap ~a declares ~s as a binding. A binding is a key code and an ~
            action, written (\"KeyW\" :forward)"
           name binding))
  (let ((key (car binding))
        (action (if (consp (cdr binding)) (second binding) (cdr binding))))
    (unless (stringp key)
      (error "keymap ~a binds ~s to ~s. A key is the string an event.code is, ~
              such as \"KeyW\" or \"ShiftLeft\""
             name key action))
    (unless (> (length key) 1)
      (error "keymap ~a binds ~s to ~s. A key is a physical position and travels ~
              as an event.code, so w is \"KeyW\" and 1 is \"Digit1\": no code is ~
              one character long, and a code is what survives the player ~
              changing layout"
             name key action))
    (unless (keywordp action)
      (error "keymap ~a binds ~a to ~s. An action is a keyword the game chose, ~
              such as :forward; this engine has no list of them and never ~
              compares one to a string"
             name key action))
    (cons key action)))

(defun %distinct (name pairs)
  "Answer PAIRS, having refused any key that appears in them twice.

THE MESSAGE NAMES BOTH ACTIONS, because that is the whole of the diagnosis: an
author who bound one key twice meant one of the two and can see immediately
which. A duplicate is not a choice the client can make -- it holds one action
per code and the second binding simply overwrites the first -- so the key would
silently do the later thing and the earlier action would have no key at all."
  (let ((seen '()))
    (dolist (pair pairs pairs)
      (let ((had (assoc (car pair) seen :test #'string=)))
        (when had
          (error "keymap ~a binds ~a to ~s and to ~s. One key is one action: ~
                  the client answers a code with what it is bound to, so the ~
                  second binding does not add a meaning, it replaces the first ~
                  and leaves ~s with no key"
                 name (car pair) (cdr had) (cdr pair) (cdr had)))
        (push pair seen)))))

(defun %entry (pair)
  (let ((entry (make-hash-table :test 'equal)))
    (setf (gethash "key" entry) (car pair)
          (gethash "action" entry) (action-name (cdr pair)))
    entry))

(defun %payload (name pairs)
  "The frame for one map: its name, and its bindings as an array of pairs.

An array and not an object, for the reason horror-lge gives at
src/server.lisp:33-34: the client walks it by index and never needs Object.keys."
  (wire:keymap :name name :keys (mapcar #'%entry pairs)))

(defun current (&optional owner)
  "The name of the map the viewer called OWNER is shipped, or NIL when there is
none. A viewer with no map of their own is shipped the current one."
  (or (and owner (d:at (d:all *owned*) owner))
      (d:held *current*)))

(defun use (name &optional owner)
  "Make the map called NAME the one clients are given, and tell everyone.

NAME may be NIL, which is a game taking the controls away deliberately -- a
cutscene, a menu that binds its own -- and ships the empty map rather than
leaving the browser holding the last one.

WITH AN OWNER it is that client's map and nobody else's, and NIL takes the
client back to the current one rather than to none.

Answers the name. Notified, so a player who picked another scheme is rebound
without reconnecting and without the game sending anything itself."
  (unless (or (null name) (named name))
    (error "no keymap named ~a is declared, so there is nothing to use. ~
            Declared: ~{~a~^ ~}"
           name (mapcar #'name (keymaps))))
  (cond ((null owner) (d:put! *current* name))
        (name (d:keep! *owned* owner name))
        (t (d:drop! *owned* owner)))
  (registry:changed :keymap (or name +none+))
  name)

(defun forget-owner (owner)
  "Drop whatever map OWNER had of their own. What a client leaving wants."
  (d:drop! *owned* owner)
  nil)

(defun forget (name)
  "Drop the keymap called NAME, and mean it.

IF IT WAS THE CURRENT ONE, NOTHING IS CURRENT AFTERWARDS. A name that answers
nothing cannot be shipped, and the alternative is a browser holding bindings
this image can no longer print. Notified as a declaration is, and what goes out
is the empty map, which is a page where no key resolves -- which is what a game
that forgot its only keymap has."
  (d:drop! *keymaps* name)
  (when (equal name (d:held *current*))
    (d:put! *current* nil))
  (d:do-map (owner had (d:all *owned*))
    (when (equal had name) (d:drop! *owned* owner)))
  (registry:changed :keymap name)
  nil)

(defun keymap (name &key bindings &allow-other-keys)
  "Declare NAME as a set of BINDINGS, each a key code and the action it means.

Answers the name, as every registering function here does. Redeclaring replaces
and re-encodes, which is what a map being edited from the REPL wants and is the
whole feature: the browser is holding the map it was handed, so the resend the
notification causes is the rebind.

THE FIRST MAP DECLARED BECOMES THE CURRENT ONE. A game with one keymap should
not have to say which of its one map is live, and the failure of not doing it
would be an empty table on the wire and every key silently dead. A game with
two calls USE and means it. The notification follows the KEEP!, so a map that
fails a check notifies nothing and the browser goes on holding the last one
that was valid."
  (unless (and (stringp name) (plusp (length name)))
    (error "a keymap is named by a string and ~s is not one" name))
  (let ((pairs (%distinct name (mapcar (lambda (b) (%pair name b)) bindings))))
    (d:keep! *keymaps* name
             (make-instance 'keymap :name name :bindings pairs
                                    :payload (%payload name pairs)))
    (unless (current)
      (d:put! *current* name))
    (registry:changed :keymap name)
    name))

(defmacro defkeymap (name &body bindings)
  "Define a named keymap with literal binding pairs. Use KEYMAP for computed bindings."
  `(keymap ,name :bindings ',bindings))

(defun frame (&optional owner)
  "The frame for the map the viewer called OWNER is shipped, encoded when that
map was declared.

The empty map when nothing is current, and never nothing: +NONE+ says why."
  (let ((found (named (current owner))))
    (if found (payload found) (%payload +none+ '()))))

(defun frames (&optional owner)
  "The keymap frames a client is greeted with, which is always exactly one."
  (list (frame owner)))

(dolist (table '(*keymaps* *current* *owned*))
  (lisp-graphics/gl/bulk:local-table table))

(defun bind-actions (host &optional (name (current)))
  "Install the active physical key map as portable press actions on HOST."
  (dolist (pair (bindings (named name)))
    (lisp-graphics/app:bind-action host (cdr pair) :key (car pair))))
