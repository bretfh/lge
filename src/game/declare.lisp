(defpackage #:lisp-graphics/game/declare
  (:use #:cl #:lisp-graphics/game/protocol)
  (:local-nicknames (#:d #:lisp-graphics/data)
                    (#:fault #:lisp-graphics/run/fault)
                    (#:actors #:lisp-graphics/run/actors)
                    (#:sock #:lisp-graphics/serve/socket)
                    (#:asset #:lisp-graphics/serve/asset)
                    (#:registry #:lisp-graphics/gl/registry)
                    (#:program #:lisp-graphics/gl/program)
                    (#:picture #:lisp-graphics/gl/texture)
                    (#:geometry #:lisp-graphics/gl/mesh)
                    (#:pass #:lisp-graphics/gl/pass)
                    (#:shader #:lisp-graphics/gl/shader)
                    (#:widgets #:lisp-graphics/ui/screen)
                    (#:sound #:lisp-graphics/audio/sound)
                    (#:emitter #:lisp-graphics/audio/emitter)
                    (#:space #:lisp-graphics/audio/space)
                    (#:mix #:lisp-graphics/audio/mix)
                    (#:keymap #:lisp-graphics/game/keymap)
                    (#:wire-graph #:lisp-graphics/wire/render)
                    (#:wire-shaders #:lisp-graphics/wire/shaders)
                    (#:wire-mesh #:lisp-graphics/wire/mesh)
                    (#:wire-texture #:lisp-graphics/wire/texture)
                    (#:wire-sound #:lisp-graphics/wire/sound)
                    (#:wire-space #:lisp-graphics/wire/space)
                    (#:wire-keymap #:lisp-graphics/wire/keymap)
                    (#:wire-uniforms #:lisp-graphics/wire/uniforms)
                    (#:wire-view #:lisp-graphics/wire/view)
                    (#:shake #:lisp-graphics/wire/handshake)
                    (#:frame #:lisp-graphics/wire/frame)
                    (#:jzon #:com.inuoe.jzon))
  (:documentation "What a client is told when it arrives: every declaration in
an order it can take them, and the two helpers a resend shares with that list.")
  (:export #:declarations #:screen-pair #:moved))
(in-package #:lisp-graphics/game/declare)

(defun screen-pair (frame)
  "A screen's draw list under the key its client files it by.

READ OFF THE FRAME, WHICH IS WHAT MAKES IT SAFE. Everything else in DECLARED is
paired with a key from the name it was registered under, but a screen is not one
declaration -- LISP-GRAPHICS/UI/SCREEN:FRAMES packs every screen together and answers one
frame a pass, plus an empty one for a pass that had rows last time and has none
now. What names those is the pass and the mesh they carry, which is exactly
LISP-GRAPHICS/WIRE/VIEW:DRAWS-KEY's two arguments and exactly what the client files them
under. Nothing is being invented here: the wire already says this is a draw
list's identity, and this reads the two fields it is made of."
  (cons (wire-view:draws-key (frame:field-of frame "pass")
                             (frame:field-of frame "mesh"))
        frame))

(defun moved (present key what frame-of gone-of)
  "Queue declarations and removals with draws for clients already drawing. A
later declaration can replace a pending removal under the same key without
overtaking earlier draws. Loading clients receive the current snapshot
through GREET."
  (let ((frame (fault:attempt (lambda ()
                                (funcall (if present frame-of gone-of)))
                              what)))
    (when frame
      (dolist (id (sock:ids))
        (when (sock:drawing-p id)
          (unless (lisp-graphics/serve/batch:gather id key frame nil (not present))
            (sock:send-to id frame :key key)
            (unless present (lisp-graphics/serve/echo:forget-key id key)))))
      t)))

(defun declarations (&key (screens t))
  "Every declaration, in the order a client can take them.

EVERY NOISE ALREADY SOUNDING, AFTER THE TABLE THAT NAMES ITS CLIPS. An emitter
is a declaration like any other here and it is in this list for the reason the
whole list exists: a client that joins a running game must be told what is true,
not only what changes next. Left out, a player who reloads the page comes back to
a building where every hum, drip and generator has gone silent and nothing will
ever mention them again -- the meshes' failure exactly, one subsystem along. AND
THE ROOMS THOSE NOISES ARE HEARD IN, before them, because a space is what a bus
is convolved through and a client that starts a hum dry and turns the room on a
frame later is a client where the building arrives after the building's sound.

PROGRAMS, THEN TEXTURES, THEN THE GRAPH, THEN MESHES. A pass names a program and
binds a texture, so both must already be held when the graph lands; a mesh and a
draw list name a layout, and the graph is what carries layouts. The draw loop
starts when the page does and runs on every frame the browser offers, so a graph
landing one frame ahead of a texture it binds is a real pass drawing with an
unbound sampler, which reads unit zero and shows whatever the last pass left.

SOUNDS GO FIRST AND NOT LAST. Nothing in the graph depends on them, so their
place in the order is decided from the other end: a play frame names a sound the
client must already hold, and a game's SETUP or its first tick may ask for one
before a single mesh has arrived. Sending the table ahead of everything costs a
few hundred bytes and means there is no window in which a play is dropped. The
clips themselves are not in this list at all -- they are URLs the browser fetches
over HTTP, and no audio byte has ever been on this socket.

THE KEYMAP GOES AHEAD OF EVEN THAT, and for the same kind of reason read from
the same end: nothing in the graph depends on it, and a player leaning on a key
while the first mesh is still arriving should have that key mean something. It
is a few hundred bytes and there is then no window in which a press resolves to
nothing. There is always exactly one, even for a game that declared no map,
because a client holding no table and a client holding an empty one are the same
client and only one of the two can be said out loud.

LOADING GOES FIRST AND IS NOT A DECLARATION AT ALL. It is the count of assets
this image is about to make the browser fetch, and everything under it names one
-- so it has to be in front of them if it is to be of any use to a page drawing a
loading screen out of it. It costs one small frame and it is keyed like the rest,
so a set that has not changed is not re-sent and one that has grown is. %RESEND
keeps it true afterwards: a game that declares geometry as the player reaches it
is a game whose total moves, and a client left holding the number from its own
connect would draw a bar out of a denominator an hour old.

WIDGETS GO LAST, BECAUSE A SCREEN IS A DRAW LIST AND NOT A DECLARATION. It names
a pass, a mesh and a layout, so every one of the four things above it has to be
held already; and unlike everything else here it is state rather than shape,
which is why a game's own first view and draw list go out after this and not
inside it. A game with no screens declared answers nothing, so this costs a game
that has no widgets exactly one NIL.

EVERY ONE IS PAIRED WITH THE KEY OF THE SLOT IT LANDS IN, and a method that adds
to this list answers pairs too. A greeting is the one send a client cannot do
without, so nothing here is ever skipped for a new arrival -- there is nothing
remembered about a client that has just connected. What the keys buy is
everything after: the tick immediately behind a greeting finds its own frames
already held and sends none of them, and the first redefinition of a declaration
this list already delivered is compared rather than sent. Unkeyed, an author
saving a buffer paid for every texture in it once per connected client no matter
how long that client had been holding it."
  (append (list (cons shake:+loading-key+ (asset:frame)))
          (mapcar (lambda (f) (cons wire-keymap:+keymap-key+ f)) (keymap:frames))
          (list (cons wire-sound:+sounds-key+ (sound:frame)))
          (mix:frames)
          (list (cons wire-shaders:+shaders-key+ (program:frame)))
          (mapcar (lambda (it) (cons (wire-texture:texture-key (picture:name it))
                                     (picture:payload it)))
                  (picture:textures))
          (list (cons wire-graph:+graph-key+ (pass:frame)))
          (mapcar (lambda (it) (cons (wire-mesh:mesh-key (geometry:name it))
                                     (geometry:payload it)))
                  (geometry:meshes))
          (space:frames)
          (emitter:frames)
          (when screens (mapcar #'screen-pair (widgets:frames)))))


(defmethod declared ((game game)) (declarations))
