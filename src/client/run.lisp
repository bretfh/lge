(defpackage #:lge2/client/run
  (:use #:cl #:jscl/ffi)
  (:import-from #:lge2/client/js #:element #:say #:complain #:aget #:alen
                #:+true+ #:+null+)
  (:import-from #:lge2/client/net #:connect #:on #:send #:*after-hello*)
  (:import-from #:lge2/client/page #:accept-navigate #:report-where #:watch-where
                #:accept-layer #:report-size)
  (:import-from #:lge2/client/touch #:watch-touch #:accept-controls #:accept-notice
                #:report-touch)
  (:import-from #:lge2/client/keep #:accept-keep #:accept-recall)
  (:import-from #:lge2/client/readback #:give-back)
  (:import-from #:lge2/client/gl #:init #:context #:add-program #:clear
                #:viewport #:set-1f)
  (:import-from #:lge2/client/target #:add-target #:readback #:fit-box
                #:fit-frame #:css-px)
  (:import-from #:lge2/client/view #:accept-steer #:*clock*)
  (:import-from #:lge2/client/render #:accept-graph #:accept-mesh
                #:accept-unmesh #:accept-draws #:frame #:graph-p
                #:accept-uniforms)
  (:import-from #:lge2/client/texture #:add-texture #:drop-texture)
  (:import-from #:lge2/client/uniforms #:accept-rows #:patch-held)
  (:import-from #:lge2/client/audio #:accept-sounds)
  (:import-from #:lge2/client/play #:accept-play #:accept-mix)
  (:import-from #:lge2/client/emitter #:accept-emit)
  (:import-from #:lge2/client/space #:accept-space)
  (:import-from #:lge2/client/skin #:accept-skeleton #:accept-pose)
  (:import-from #:lge2/client/sprite #:draw-quads)
  (:import-from #:lge2/client/target #:screen-size)
  (:import-from #:lge2/wire/shaders #:shaders-programs)
  (:import-from #:lge2/wire/render #:render-targets)
  (:import-from #:lge2/wire/handshake #:ready #:progress)
  (:import-from #:lge2/client/loading #:moved #:held #:octets #:waiting #:lost
                #:expect #:millis)
  (:import-from #:lge2/wire/handshake #:loading-assets #:loading-octets)
  (:import-from #:lge2/client/probe #:accept-pong #:note-frame #:note-start)
  (:import-from #:lge2/client/input #:send-look #:send-hover #:watch-input #:accept-grab
                #:report-in)
  (:import-from #:lge2/wire/view #:look)
  (:import-from #:lge2/client/blend #:accept-whole-view)
  (:import-from #:lge2/wire/scene #:config-width #:config-height #:config-clear
                #:config-program #:config-shape #:scene-packed #:scene-tint
                #:scene-count #:scene-time #:act)
  (:documentation "The page: the socket's handlers, the frame loop, and the
input.

TWO PATHS AND ONE LOOP. A game that declares a render graph gets its passes
walked; a game that sends a config and a scene gets the sprite path it always
had. Neither knows about the other and the loop chooses between them by asking
whether a graph arrived. The sprite path is not a legacy: it is a game that
declared no passes, and it stays exactly as fast as it was.

A FRAME IS PARKED AND FLUSHED AND NOT APPLIED WHERE IT LANDS. A shaders or a
render frame can beat the GL context -- a socket that opened before INIT
returned, a context a browser refused and a page that carried on -- and a
handler that reached for the context would throw inside the socket callback,
which is a place nothing looks. Parked frames are applied the moment there is a
context to apply them to and once a frame after that, so the order they arrived
in is the order they take effect in.

THE POINTER GOES UP AS ACCUMULATED DELTAS, ONCE A FRAME. A mousemove callback
can fire many times between two frames, and one LOOK frame per event is a socket
carrying a hundred messages a second to say what one could. unadjustedMovement
asks the browser for raw counts: pointer acceleration is a desktop's idea about
a cursor, and applying it to a camera makes a slow turn and a fast turn cover
different angles for the same physical distance.

HELD KEYS ARE RELEASED WHEN THE POINTER UNLOCKS. Escape leaves the lock and the
browser sends no keyup for anything that was down, so a player holding forward
when they alt-tab walks into a wall until they come back.

THE CONTEXT IS ASKED FOR A DEPTH BUFFER, WHICH GL.LISP'S DEFAULT SAYS IT SHOULD
NOT BE. That default is right about the sprite path and wrong about this file. A
context's attributes are fixed for the life of the page and are chosen here,
before a socket has opened; whether any pass depth-tests into the canvas is
decided by a render frame that has not arrived yet and may never. Getting it
wrong the other way is silent: depth testing against a buffer that is not there
passes every fragment, so the world draws inside out and nothing anywhere says
why. One depth buffer on the default framebuffer is the price of that not being
possible, and the sprite path never turns the test on, so it pays for the memory
and nothing else.")
  (:export #:boot #:give-back #:*canvas* #:*packed* #:*count* #:*program*
           #:*readback*))
(in-package #:lge2/client/run)

(defvar *canvas* nil)
(defvar *packed* nil)
(defvar *tint* nil)
(defvar *count* 0)
(defvar *time* 0.0)
(defvar *program* nil)
(defvar *shape* nil)
(defvar *width* 960)
(defvar *height* 540)
(defvar *clear* '(0.0 0.0 0.0)
  "What the sprite path clears to before a game says otherwise.

BLACK, BECAUSE A GAME WITH A RENDER GRAPH REACHES THIS AND SHOULD NOT SEE IT.
DRAW falls through to the sprite path until a graph arrives, so every 3D game
here cleared to a dark blue-grey for the frames between the socket opening and
the render frame landing -- a flash of the wrong colour at the one moment a page
is trying to look as if it has not started. The page behind the canvas is black
and so is this; a sprite game sends its own in CONFIG.")
(defvar *ready* nil)
(defvar *drawn* 0)
(defvar *parked-shaders* nil)
(defvar *parked-render* nil)
(defvar *last* nil)
(defvar *readback* nil
  "Whether this page was asked to hand its canvas back rather than be looked at.

A harness driving a real browser has no way to see a canvas: a screenshot races
the compositor and reports black, and a page holding a live socket and a
requestAnimationFrame loop never goes idle, so headless virtual time never
finishes. In this mode the page draws a few frames, reads the pixels back with
readPixels, writes what it found into the DOM, and CLOSES THE SOCKET so it has
nothing left to do.")
(defvar *given-back* nil)

(defparameter +settle+ 4
  "Frames to draw before the readback is believed.

The graph, the shaders, the meshes and the first draw list arrive as separate
frames and the loop runs between them, so the first frame after the socket
opened is drawn out of whatever had arrived by then.")

(defun %apply-shaders (parsed)
  (let ((programs (shaders-programs parsed)))
    (dotimes (i (alen programs))
      (let* ((p (aget programs i))
             (name (clstring (oget p "name"))))
        (add-program name (oget p "vertex") (oget p "fragment")
                     (oget p "uniforms"))
        (say (concatenate 'string "program ok: " name))))
    (setf *ready* t)))

(defvar *declared* nil
  "The screen size the graph declared, as (width . height), or NIL before one
has. What the canvas is a whole multiple of, and what a press is reported in.")

(defvar *graph* nil
  "The last render frame accepted, kept so a window that changes size can have
its canvas-sized targets remade against the new canvas.")

(defun %resize (size)
  "Size the canvas for what the graph declared, if it declared one.

THE DECLARED SIZE IS THE SMALLEST THE PICTURE IS DRAWN AT. The framebuffer is a
whole multiple of it -- FIT-FRAME -- and the CSS size is the largest box of that
shape the window will take -- FIT-BOX -- and the two are not the same number. A
press is reported in the declared pixels whichever they are, which is what
LGE2/CLIENT/INPUT:REPORT-IN is told here."
  (unless size (%fill))
  (when size
    (setf *declared* size)
    (let* ((fit (fit-frame size))
           (box (fit-box size))
           (style (oget *canvas* "style")))
      (setf (oget *canvas* "className") (jsstring "")
            *width* (car fit)
            *height* (cdr fit)
            (oget *canvas* "width") (car fit)
            (oget *canvas* "height") (cdr fit)
            (oget style "width") (css-px (car box))
            (oget style "height") (css-px (cdr box)))
      (report-in (car size) (cdr size))
      (viewport (car fit) (cdr fit)))))

(defun %fill ()
  (let* ((wide (max 1 (oget #j:window "innerWidth")))
         (high (max 1 (oget #j:window "innerHeight")))
         (dpr (min 2 (max 1 (oget #j:window "devicePixelRatio"))))
         (style (oget *canvas* "style")))
    (setf *declared* :fill
          (oget *canvas* "className") (jsstring "lge2-fill")
          *width* (floor (* wide dpr))
          *height* (floor (* high dpr))
          (oget *canvas* "width") *width*
          (oget *canvas* "height") *height*
          (oget style "width") (css-px wide)
          (oget style "height") (css-px high))
    (report-in wide high)
    (viewport *width* *height*)))

(defun %refit ()
  "The window changed size: fit the canvas again and remake the targets that
follow it. Nothing to do before a graph has arrived."
  (when (and *declared* *graph* (context))
    (%resize (if (eq *declared* :fill) nil *declared*))
    (accept-graph *graph* (oget *canvas* "width") (oget *canvas* "height"))))

(defun %flush ()
  "Apply whatever is parked, if there is a context to apply it to."
  (when (context)
    (let ((waiting *parked-shaders*))
      (when waiting
        (setf *parked-shaders* nil)
        (%apply-shaders waiting)))
    (let ((waiting *parked-render*))
      (when waiting
        (setf *parked-render* nil
              *graph* waiting)
        (%resize (screen-size (render-targets waiting)))
        (accept-graph waiting (oget *canvas* "width") (oget *canvas* "height"))))))

(defun %shaders (parsed)
  (setf *parked-shaders* parsed)
  (%flush))

(defun %render (parsed)
  (setf *parked-render* parsed)
  (%flush))

(defun %mesh (parsed)
  (%flush)
  (accept-mesh parsed))

(defun %unmesh (parsed)
  (%flush)
  (accept-unmesh parsed))

(defun %texture (parsed)
  (%flush)
  (add-texture parsed))

(defun %untexture (parsed)
  (%flush)
  (drop-texture (clstring (oget parsed "name"))))

(defun %skeleton (parsed)
  (%flush)
  (accept-skeleton parsed))

(defun %pose (parsed)
  (%flush)
  (accept-pose parsed))

(defun %view (parsed)
  "Where it is seen from and where the ears are: the eye is already on this one."
  (%flush)
  (accept-whole-view parsed)
  (lge2/client/skin::note-stream parsed))

(defun %uniforms-frame (parsed)
  (%flush)
  (accept-uniforms parsed))

(defun %rows-frame (parsed)
  (%flush)
  (accept-rows parsed))

(defun %instances (parsed)
  (%flush)
  (lge2/client/instances:accept-instances parsed))

(defun %draws (parsed)
  (%flush)
  (lge2/client/arrive:arrive-draws parsed)
  (lge2/client/skin::note-stream parsed))

(defun %config (parsed)
  (let ((box (config-clear parsed)))
    (setf *width* (config-width parsed)
          *height* (config-height parsed)
          *program* (config-program parsed)
          *shape* (config-shape parsed))
    (unless (eq box nil)
      (setf *clear* (list (aget box 0) (aget box 1) (aget box 2))))
    (setf (oget *canvas* "width") *width*
          (oget *canvas* "height") *height*)
    (viewport *width* *height*)))

(defun %scene (parsed)
  (setf *packed* (scene-packed parsed)
        *tint* (scene-tint parsed)
        *count* (scene-count parsed)
        *time* (scene-time parsed)))

(defun %sprites ()
  (clear (first *clear*) (second *clear*) (third *clear*))
  (when (and *ready* *program* *packed* (plusp *count*))
    (set-1f *program* "u_time" *time*)
    (draw-quads *program* *packed* *tint* *count* *width* *height* *shape*)))

(defun draw (seconds)
  (if (graph-p)
      (frame (oget *canvas* "width") (oget *canvas* "height") seconds)
      (%sprites))
  (setf *drawn* (+ *drawn* 1)))

(defun %seconds (stamp)
  (let ((was *last*))
    (setf *last* stamp)
    (if (null was) 0.0 (min 0.1 (/ (- stamp was) 1000.0)))))

(defun %drew-something ()
  (and *ready* (>= *drawn* +settle+) (or (plusp *count*) (graph-p))))

(defun %loading (parsed)
  (expect (loading-assets parsed) (loading-octets parsed)))

(defvar *told-progress* -1)

(defun %say-progress ()
  "Tell the server how much of what it named has arrived, when that changed.

ON A CHANGE AND NOT A TIMER, and once a frame rather than once an asset:
LGE2/CLIENT/LOADING bumps one counter from every recorder, so a frame where
nothing landed costs a comparison and a greeting whose hundred fetches answer in
bursts sends one report for all of them. Sent before anything has drawn, unlike
%SAY-READY: the seconds the page cannot draw in are what it is for."
  (let ((now (moved)))
    (unless (= now *told-progress*)
      (setf *told-progress* now)
      (send (progress :held (held) :octets (octets)
                      :waiting (waiting) :lost (lost)
                      :millis (millis))))))

(defvar *told-ready* nil)

(defun %say-ready ()
  "Tell the server, once, the first time a frame actually drew.

HELLO SAYS THE IMAGES AGREE AND THIS SAYS THE PAGE CAN DRAW. The server gates its
per-tick broadcasts on this rather than on hello, which is sent before a program
is compiled or a mesh uploaded. Measured on examples/flock: hello lands after 54
bytes and this after 20,263, so the window is four frames -- worth not sending,
and much smaller than it looked from the connect bench, where the megabyte behind
it turned out to be the game talking to a page that could draw perfectly well.

%DREW-SOMETHING and not merely a first pass through the loop. The loop runs from
boot, long before there is a program to use or a mesh to draw, and answering
early would restore exactly the thing this removes."
  (unless *told-ready*
    (when (%drew-something)
      (setf *told-ready* t)
      (send (ready :frames *drawn*)))))

(defun %tick (stamp)
  (handler-case (progn (note-start) (%flush) (lge2/client/trace:span ("frame") (draw (%seconds stamp)))
                       (lge2/client/skin::present-streams)
                       (note-frame stamp)
                       (send-look) (send-hover) (%say-ready) (%say-progress))
    (error (e) (complain (concatenate 'string "the frame threw: "
                                      (princ-to-string e)))))
  (if (and *readback* (not *given-back*) (%drew-something))
      (handler-case (progn (setf *given-back* t) (give-back *canvas*))
        (error (e) (complain (concatenate 'string "readback: "
                                          (princ-to-string e)))))
      (#j:requestAnimationFrame #'%tick)))

(defun boot ()
  (handler-case
      (progn
        (setf *canvas* (element "view"))
        (when (or (eq *canvas* nil) (eq *canvas* +null+))
          (error "the page has no canvas called view"))
        (setf *readback*
              (and (search "readback"
                           (clstring (oget #j:window:location "search")))
                   t))
        (init *canvas* *readback* t)
        (add-target "screen" 0 0 "RGBA8" t t
                    (oget *canvas* "width") (oget *canvas* "height"))
        ((oget #j:window "addEventListener") "resize"
         (lambda (event) (declare (ignore event)) (%refit)))
        (on "loading" #'%loading)
        (on "shaders" #'%shaders)
        (on "config" #'%config)
        (on "scene" #'%scene)
        (on "render" #'%render)
        (on "mesh" #'%mesh)
        (on "texture" #'%texture)
        (on "untexture" #'%untexture)
        (on "unmesh" #'%unmesh)
        (on "skeleton" #'%skeleton)
        (on "pose" #'%pose)
        (on "view" #'%view)
        (on "steer" #'accept-steer)
        (on "rows" #'%rows-frame)
        (on "uniforms" #'%uniforms-frame)
        (on "patch" (lambda (parsed) (patch-held parsed *clock*)))
        (on "instances" #'%instances)
        (on "draws" #'%draws)
        (on "grab" #'accept-grab)
        (on "pong" #'accept-pong)
        (on "sounds" #'accept-sounds)
        (on "play" #'accept-play)
        (on "emit" #'accept-emit)
        (on "space" #'accept-space)
        (on "mix" #'accept-mix)
        (on "navigate" #'accept-navigate)
        (on "layer" #'accept-layer)
        (on "controls" #'accept-controls)
        (on "notice" #'accept-notice)
        (on "keep" #'accept-keep)
        (on "recall" #'accept-recall)
        (setf *after-hello* (lambda () (report-where) (report-size) (report-touch)))
        (watch-where)
        (connect)
        (watch-input *canvas*)
        (watch-touch *canvas*)
        (#j:requestAnimationFrame #'%tick)
        (say "lge2 client up"))
    (error (e)
      (complain (concatenate 'string "the client did not start: "
                             (princ-to-string e))))))

(boot)
