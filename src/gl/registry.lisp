(defpackage #:lisp-graphics/gl/registry
  (:use #:cl)
  (:local-nicknames (#:d #:lisp-graphics/data)
                    (#:fault #:lisp-graphics/run/fault))
  (:documentation "One place to hear that a declaration changed.

EVERY REGISTRY UNDER src/gl IS A d:table AND KEEPING SOMETHING IN ONE IS THREE
LINES THAT CALL NOTHING. That is the whole reason this file exists. Before it,
one registry of nine said anything when an author redefined a declaration, and
even that one only reached a browser because a game hand-wired the callback.
Redefining a mesh, a texture, a layout, a pass or a target at a live REPL
changed the image and nothing else: what the browser held stayed what it was
handed when it connected. Layouts, targets and passes merely APPEARED live,
because all three ride on the one graph frame that a shader edit happened to
resend, so the moment a session contained no shader edit they stopped being
live too and nothing anywhere said so.

WHAT TRAVELS IS A KIND AND A NAME AND NEVER THE OBJECT. A listener that means
to resend looks the name up itself, so what goes on the wire is what is
registered at the moment of sending rather than what was registered at the
moment of the notification. Two redefinitions of one texture a millisecond
apart otherwise race: each notification carries the value it was made with, the
second listener call can run before the first, and the browser is left holding
the older of the two with the newer one already discarded. Looking the name up
makes the worst case a resend of the current value twice, which is bytes, and
never the wrong value once, which is a bug an author cannot see.

THE KIND IS A KEYWORD SO THAT ONE LISTENER CAN SERVE EVERY REGISTRY. The engine
sends :LAYOUT, :PROGRAM, :MESH, :TARGET, :TEXTURE and :PASS. A subscriber
decides from the kind what a change is worth: a mesh or a texture is a frame of
its own, and a layout, a target or a pass is the graph frame they share. Six
tables notifying through six mechanisms would be six places to register a
subscriber and six to forget one.

NOTHING HERE BROADCASTS AND THERE IS NO DEFAULT LISTENER. This is the mechanism
and not the policy. src/gl declares what a renderer is to be told and holds no
socket, no client and no session, and it is worth keeping it that way: the same
declarations are read by tests, by tools and by a build that never opens a
port. Whatever turns a change into a frame lives above this and subscribes.")
  (:export #:watch #:unwatch #:listeners #:changed))
(in-package #:lisp-graphics/gl/registry)

(defvar *listeners* (d:table)
  "Named listeners, each called with the kind and the name of whatever was
registered, redeclared or forgotten.

A table and not one function slot because there is more than one subscriber.
The serve layer hangs a resend here; a game watches for the declarations its own
scene is built from; a test watches to find out what a form caused. Under a
single slot the second one to start silently replaced the first, and what you
had was live editing that worked until the afternoon you added a second thing
that cared.")

(defun watch (name function)
  "Call FUNCTION with a kind and a name whenever a declaration of that kind
changes.

NAME is the listener's own and has nothing to do with what is being watched:
registering twice under one name replaces rather than doubles, so reloading the
file that calls WATCH does not leave two listeners where the author wrote one.
There is no filtering by kind here on purpose. A listener that cares about one
kind tests for it in a line; a subscription language that could express the
question would be larger than every listener that ever asked it."
  (d:keep! *listeners* name function)
  name)

(defun unwatch (name)
  "Take the listener registered under NAME back off. Unknown names are no
error, so unwinding a subscription is unconditional."
  (d:drop! *listeners* name)
  nil)

(defun listeners ()
  "Every listener now registered, as a map of listener name to function."
  (d:all *listeners*))

(defun changed (kind name)
  "Tell everyone listening that the KIND called NAME was registered, redeclared
or forgotten.

CALL THIS AFTER THE d:keep! AND NEVER BEFORE, AND AFTER THE d:drop! IN A FORGET.
Both halves matter. A listener that resends looks the name up, so called first
it reads the value the redefinition was meant to replace and sends the old one,
which is exactly the staleness the mechanism exists to end. And a listener that
throws unwinds, so called first it takes the registration down with it: an
author's socket dying would mean their next DEFMESH did not register in the
image either, and the failure would be a mesh that is simply not there.

A FORGET NOTIFIES WITH THE SAME KIND AND NAME AS A REGISTRATION. A client
holding a mesh the server has dropped is exactly as wrong as one holding a
stale mesh, and the listener can tell the two apart by looking the name up and
finding nothing. Nothing is notified for a declaration that was refused or a
forget that was refused, because neither changed anything: refusal happens
before the keep!, so an invalid DEFTEXTURE raises and returns without ever
reaching here, and the browser goes on holding the last version that was valid.

EVERY LISTENER RUNS UNDER ITS OWN FAULT:ATTEMPT, labelled with its own name.
One subscriber's resend failing must not cost the others theirs: a game whose
socket has gone away would otherwise stop the engine's own listener from ever
hearing about a declaration again, and the symptom is live editing that worked
this morning. ATTEMPT and not IGNORE-ERRORS, which is the rule everywhere under
src: what threw is in FAULT:FAULTS under the listener's name, rather than a
change that quietly did not arrive.

WHAT THIS COSTS IS THE AUTHOR'S BUSINESS. Re-evaluating the buffer a declaration
sits in notifies again, and a listener that resends will send it again. There is
deliberately no threshold here: a size limit in the mechanism is a redefinition
that silently does not arrive, which is worse than a slow one that does, and it
would be reached by exactly the assets an author most wants to iterate on. A
listener that wants to know may log the size it is about to send.

THE NUMBER THAT USED TO BE IN THIS PARAGRAPH WAS 757 KB AND IT WAS STALE. It was
written when a texture's levels travelled inline and it survived two changes that
falsified it: LISP-GRAPHICS/GL/BULK caps an inline declaration at sixty-four kilobytes and
sends anything larger as a URL, and the resend path keys its frames so that an
unchanged one is compared and not sent. Measured now, in make bench, five
evaluations of examples/stage's DEFTEXTURE put 362 bytes and one frame on the
wire where they used to put 1,810 and five. This engine has a meter precisely
because horror-lge carries two sincere figures that disagree by a documented
factor of sixteen, and a docstring here repeating a number nobody re-measured
would be the third."
  (d:do-map (who listener (d:all *listeners*))
    (fault:attempt (lambda () (funcall listener kind name)) who)))
