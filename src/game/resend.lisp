(defpackage #:lisp-graphics/game/resend
  (:use #:cl)
  (:import-from #:lisp-graphics/game/declare #:screen-pair #:moved)
  (:local-nicknames (#:sock #:lisp-graphics/serve/socket)
                    (#:batch #:lisp-graphics/serve/batch)
                    (#:asset #:lisp-graphics/serve/asset)
                    (#:registry #:lisp-graphics/gl/registry)
                    (#:program #:lisp-graphics/gl/program)
                    (#:picture #:lisp-graphics/gl/texture)
                    (#:geometry #:lisp-graphics/gl/mesh)
                    (#:pass #:lisp-graphics/gl/pass)
                    (#:widgets #:lisp-graphics/ui/screen)
                    (#:sound #:lisp-graphics/audio/sound)
                    (#:space #:lisp-graphics/audio/space)
                    (#:keymap #:lisp-graphics/game/keymap)
                    (#:wire-graph #:lisp-graphics/wire/render)
                    (#:wire-shaders #:lisp-graphics/wire/shaders)
                    (#:wire-mesh #:lisp-graphics/wire/mesh)
                    (#:wire-texture #:lisp-graphics/wire/texture)
                    (#:wire-sound #:lisp-graphics/wire/sound)
                    (#:wire-space #:lisp-graphics/wire/space)
                    (#:wire-keymap #:lisp-graphics/wire/keymap)
                    (#:shake #:lisp-graphics/wire/handshake))
  (:export #:offer #:listen-for #:+listener+))
(in-package #:lisp-graphics/game/resend)

(defparameter +listener+ :lisp-graphics-game
  "The name this file's registry listener registers under. Named so a game may
unwatch it deliberately, and so registering twice replaces rather than doubles.")

(defun offer (id frame key &optional force)
  "One frame to one client that can draw, under KEY. What a tick's per-client
send is, on the terms BROADCAST has always had: a client that cannot draw yet is
not sent to."
  (when (sock:drawing-p id)
    (sock:send-to id frame :key key :force force)))

(defun %resend (kind name)
  "One registry's change, as the frame that carries it.

KEYMAPS GO PER CLIENT, because a map may be one client's: see LISP-GRAPHICS/GAME/KEYMAP:USE.
A client with no map of their own is offered the current one and the echo
decides, which is what the broadcast did one comparison at a time.

A SPACE SENDS ITSELF AND NOT THE TABLE OF THEM, unlike a sound, because a space
is declared one at a time and carries an impulse response that is tens of
kilobytes behind its own URL. Only a NEW RESPONSE arrives here: a wet level
moving is a state a game sends on its tick and not a redefinition, which is why
LISP-GRAPHICS/AUDIO/SPACE notifies for one and not the other -- otherwise walking through
a doorway would resend every room in the building sixty times a second and say
so in the log each time.

WIDGETS GO PER CLIENT AND KEYED, and both are new. A screen may be one client's
-- see LISP-GRAPHICS/UI/SCREEN -- so the pack is built for each viewer; and a draw list
has a key the client files it under, so a screen that did not change is a string
comparison and not a resend. Unkeyed, every forget of anything put every screen
on every socket. AND ONLY TO WHOEVER SEES IT: NAME is the registry key, which
carries the owner of an owned screen; a shared screen goes to everyone and one
player's menu goes to that player. Repacking every viewer for every change was
quadratic in the players.

LAYOUT, TARGET AND PASS ALL SEND THE SAME FRAME, because the graph is declared as
one thing and a client holding a new pass against an old layout holds two
descriptions of one world. A program change sends the shaders frame and the graph
with it, for the same reason: a pass names a program and the two must move
together.

A FONT SENDS NOTHING AND THAT IS NOT AN OVERSIGHT. A font is metrics, and metrics
are what the server measures and wraps with before it packs a single row: the
browser is handed quads and an atlas and never learns what a glyph is. Its sheet
is a texture and travels as one, under its own arm.

A KEYMAP SENDS WHICHEVER MAP IS CURRENT AND NOT THE ONE THAT CHANGED. A game
may hold several and only one is on the wire, so what a redefinition means is
that the current map may now be different from what the browser has -- which is
true whether the map that moved was the current one, or the change was a game
switching to another. Sending the current one covers both and costs a few
hundred bytes; deciding here which case it was would mean this file knowing
which of the two things a keymap notification can be.

A SOUND SENDS THE WHOLE SOUND TABLE, because the table is declared as one frame.
It is names, buses, gains, intervals and URLs and it is smaller than a single mip
level, so there is nothing to save by sending one entry, and the client rebuilds
its table from it without disturbing a bus the player has already turned.

AN ASSET SENDS NOTHING BY ITSELF, and answering NIL is how it says so. It is
octets behind a URL and no client is told about it directly: the declaration
that owns those octets registers a moment later and its frame carries the URL,
so a send here would be a frame about bytes ahead of the frame that says what
they are for.

A WIDGET SENDS EVERY SCREEN AND NOT THE ONE THAT MOVED. A draw list is keyed on
the client by its pass and its mesh and replaces what was there, and every
widget primitive is drawn against one quad, so one screen's frames would erase
another's. LISP-GRAPHICS/UI/SCREEN:FRAMES packs them together for that reason and is
already the cheapest thing that is correct: what a menu costs is its own rows.
This arm covers a widget being declared as well as a screen being declared,
which is right -- a new prop on a widget changes what its trees draw as.

EVERY FRAME HERE CARRIES THE KEY OF THE SLOT IT LANDS IN, and this is the path
that pays for it. A redefinition is what an author does over and over, and most
of the time what comes out the far end is the bytes that were already there: a
buffer saved re-evaluates every declaration in it, and a re-evaluated DEFPROGRAM
sends the graph frame from this arm and again from every pass that named the
program. Keyed, the second of any pair of identical frames is a string
comparison. Measured in make bench: five evaluations of one unchanged DEFTEXTURE
went from five frames and 1,810 bytes to one and 362. Nothing is filtered, nothing is
thresholded, and nothing decides for the author which of their declarations are
too expensive to be live -- the frame is built either way, and it is the socket
that is spared.

The keys are the wire's own and not spelled here. A client holds one graph, one
shader table, one sound table and one keymap, and it holds a mesh and a picture
under their names; LISP-GRAPHICS/SERVE/ECHO says what happens to a picture that sends a
key finer than that, which is that the drop and the redeclaration cancel and the
card keeps geometry the server believes it took back.

Answers whether anything went, because the line %LISTEN prints says a
declaration was resent and it should only say that when one was."
  (case kind
    ((:layout :target :pass)
     (sock:broadcast (pass:frame) :key wire-graph:+graph-key+) t)
    (:program (sock:broadcast (program:frame) :key wire-shaders:+shaders-key+)
              (sock:broadcast (pass:frame) :key wire-graph:+graph-key+)
              t)
    (:mesh (moved (geometry:named name) (wire-mesh:mesh-key name) "a mesh"
                   (lambda () (geometry:frame name))
                   (lambda () (geometry:unmesh-frame name))))
    (:texture (moved (picture:named name) (wire-texture:texture-key name)
                      "a texture"
                      (lambda () (picture:frame name))
                      (lambda () (picture:untexture-frame name))))
    (:font nil)
    (:keymap (dolist (id (sock:ids) t)
               (offer id (keymap:frame id) wire-keymap:+keymap-key+)))
    (:sound (sock:broadcast (sound:frame) :key wire-sound:+sounds-key+) t)
    (:space (moved (space:named name) (wire-space:space-key name) "a space"
                    (lambda () (space:frame-of (space:named name)))
                    (lambda () (wire-space:space :name name :stop t))))
    (:asset (sock:broadcast (asset:frame) :key shake:+loading-key+) nil)
    (:widget (let ((any nil)
                   (viewers (widgets:viewers-of name)))
               (dolist (id (if (eq viewers :all) (sock:ids) viewers) any)
                 (when (member id (sock:ids) :test #'equal)
                   (dolist (frame (widgets:frames id))
                     (let ((pair (screen-pair frame)))
                       (setf any t)
                       (unless (batch:gather id (car pair) (cdr pair))
                         (offer id (cdr pair) (car pair)))))))))
    (t (format t "~&; nothing resends a ~(~a~), so ~a changed and no client ~
                  heard. Add an arm to %RESEND~%"
               kind name)
       nil)))

(defun listen-for (live-p)
  "Resend whatever changed, and say what went.

NOTHING IS FILTERED ON SIZE. A redefinition is a network event, and an author
who cannot see that a keystroke was one will wonder why the page stutters when
they save. Saying which declaration moved is what makes that visible without
deciding for them which ones are too expensive to be live. What it says is what
went: a frame the client was already holding is not resent and this line is not
printed for it."
  (registry:watch
   +listener+
   (lambda (kind name)
     (when (and (funcall live-p) sock:*server*
                (or (not (typep sock:*server* 'sock::server)) (sock:ids)))
       (when (%resend kind name)
         (format t "~&; resent ~(~a~) ~a~%" kind name))))))
