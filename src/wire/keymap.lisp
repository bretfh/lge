(defpackage #:lisp-graphics/wire/keymap
  (:use #:cl #:lisp-graphics/wire/frame)
  (:documentation "What a key means, sent from the image that decided it.

THE CLIENT HOLDS NO BINDINGS AND LEARNS EVERY ONE OF THEM FROM THIS FRAME.
horror-lge's client/input.lisp:5-8 states the principle and this is the same
arrangement: a key code arrives paired with an action name, everything
downstream asks for the action, and rebinding is a redefinition here and a
resend rather than anything the browser is rebuilt for. Before it, every game
in this tree wrote its own (STRING= NAME \"KeyW\"), so a player who wanted the
arrow keys had to edit the game and recompile the client.

A KEY IS A PHYSICAL POSITION AND TRAVELS AS AN event.code. \"KeyW\" and never
\"w\": a code names the key one row up and one over from the left of the home
row, whatever the layout has printed on it, so a French player's ZQSD falls
where an English player's WASD does with nothing declared twice. event.key is
the character, which changes under a layout, under a shift and under a dead
key, and a controls table built out of it is a table that stops working when
somebody switches to Dvorak.

KEYS SHIP AS AN ARRAY OF PAIRS AND NOT AS AN OBJECT, which is horror-lge's
choice at src/server.lisp:33-34 and its stated reason: the client walks the
array by index rather than needing Object.keys, which JSCL does not wrap and
which would be a second thing to be wrong about. Each entry is a key and the
action it stands for, and the order is the order the map was declared in, so a
rebinding screen listing them lists them the way the author wrote them.

ONE MAP TRAVELS AND IT IS WHOLE. A client holding half a table has no way to
know that is what it holds, and a partial resend would leave a key bound to
something the server stopped meaning. The frame carries the name of the map as
well, because a client that can say which map it is holding is a client whose
screenshot can be read.")
  (:export #:keymap #:keymap-name #:keymap-keys #:+keymap-key+))
(in-package #:lisp-graphics/wire/keymap)

(defparameter +keymap-key+ "keymap"
  "The one slot a client holds its bindings in.

Not keyed by the map's name, though the frame carries one. A game holding three
maps has one on the wire, so keyed by name a switch to a map that was current a
moment ago would find its bytes remembered and send nothing, and the page would
go on resolving keys against the map it was already holding -- which is the map
the game just switched away from.")

(defframe keymap ()
  (name :string)
  (keys :vector))
