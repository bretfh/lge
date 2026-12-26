(defpackage #:lisp-graphics/client/run
  (:use #:cl #:jscl/ffi)
  (:import-from #:lisp-graphics/client/js #:element #:say #:complain #:aget #:alen
                #:+true+ #:+null+)
  (:import-from #:lisp-graphics/client/net #:connect #:on #:send #:*after-hello*)
  (:import-from #:lisp-graphics/client/page #:accept-navigate #:report-where #:watch-where
                #:accept-layer #:report-size)
  (:import-from #:lisp-graphics/client/touch #:watch-touch #:accept-controls #:accept-notice
                #:report-touch)
  (:import-from #:lisp-graphics/client/keep #:accept-keep #:accept-recall)
  (:import-from #:lisp-graphics/client/readback #:give-back)
  (:import-from #:lisp-graphics/client/gl #:init #:context #:add-program #:clear
                #:viewport #:set-1f)
  (:import-from #:lisp-graphics/client/target #:add-target #:readback #:fit-box
                #:fit-frame #:css-px)
  (:import-from #:lisp-graphics/client/view #:accept-steer #:*clock*)
  (:import-from #:lisp-graphics/client/render #:accept-graph #:accept-mesh
                #:accept-unmesh #:accept-draws #:frame #:graph-p
                #:accept-uniforms)
  (:import-from #:lisp-graphics/client/texture #:add-texture #:drop-texture)
  (:import-from #:lisp-graphics/client/uniforms #:accept-rows #:patch-held)
  (:import-from #:lisp-graphics/client/audio #:accept-sounds)
  (:import-from #:lisp-graphics/client/play #:accept-play #:accept-mix)
  (:import-from #:lisp-graphics/client/emitter #:accept-emit)
  (:import-from #:lisp-graphics/client/space #:accept-space)
  (:import-from #:lisp-graphics/client/skin #:accept-skeleton #:accept-pose)
  (:import-from #:lisp-graphics/client/sprite #:draw-quads)
  (:import-from #:lisp-graphics/client/target #:screen-size)
  (:import-from #:lisp-graphics/wire/shaders #:shaders-programs)
  (:import-from #:lisp-graphics/wire/render #:render-targets)
  (:import-from #:lisp-graphics/wire/handshake #:ready #:progress)
  (:import-from #:lisp-graphics/client/loading #:moved #:held #:octets #:waiting #:lost
                #:expect #:millis)
  (:import-from #:lisp-graphics/wire/handshake #:loading-assets #:loading-octets)
  (:import-from #:lisp-graphics/client/probe #:accept-pong #:note-frame #:note-start)
  (:import-from #:lisp-graphics/client/input #:send-look #:send-hover #:watch-input #:accept-grab
                #:report-in)
  (:import-from #:lisp-graphics/wire/view #:look)
  (:import-from #:lisp-graphics/client/blend #:accept-whole-view)
  (:import-from #:lisp-graphics/wire/scene #:config-width #:config-height #:config-clear
                #:config-program #:config-shape #:scene-packed #:scene-tint
                #:scene-count #:scene-time #:act)
  (:documentation "Run the browser frame loop and dispatch server messages.

Choose the graph renderer once a graph arrives. A config and scene
alone drive the sprite renderer. Request depth when creating the context
because future passes can enable depth testing after startup.

Queue frames that arrive before GL initialization. Flush them in order
when a context is available and before drawing. The input module sends
accumulated movement once per frame and handles focus changes.")
  (:export #:boot #:give-back #:*canvas* #:*packed* #:*count* #:*program*
           #:*readback*))
(in-package #:lisp-graphics/client/run)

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
        (handler-case
            (progn
              (add-program name (oget p "vertex") (oget p "fragment") (oget p "uniforms"))
              (say (concatenate 'string "program ok: " name)))
          (error (cause)
            (if (lisp-graphics/client/gl:program-named name)
                (say (concatenate 'string "program retained: " name " " (princ-to-string cause)))
                (error "~a" cause))))))
    (setf *ready* t)))

(defvar *declared* nil
  "The screen size the graph declared, as (width . height), or NIL before one
has. What the canvas is a whole multiple of, and what a press is reported in.")

(defvar *graph* nil
  "The last render frame accepted, kept so a window that changes size can have
its canvas-sized targets remade against the new canvas.")

(defvar *viewport* nil "The part of the view this page draws its scene in, or NIL for the whole page.")
(defun %resize (size)
  "Size the canvas for what the graph declared, if it declared one.

THE DECLARED SIZE IS THE SMALLEST THE PICTURE IS DRAWN AT. The framebuffer is a
whole multiple of it -- FIT-FRAME -- and the CSS size is the largest box of that
shape the window will take -- FIT-BOX -- and the two are not the same number. A
press is reported in the declared pixels whichever they are, which is what
LISP-GRAPHICS/CLIENT/INPUT:REPORT-IN is told here."
  (when (lisp-graphics/client/dom:open-p) (setf size nil))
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

(defun %room ()
  (if *viewport* (cons (oget *viewport* "clientWidth") (oget *viewport* "clientHeight"))
      (cons (oget #j:window "innerWidth") (oget #j:window "innerHeight"))))
(defvar *room* nil)
(defun %place ()
  (setf *viewport* (lisp-graphics/client/dom:place-canvas *canvas*))
  (let ((room (cons (lisp-graphics/client/dom:open-p) (%room))))
    (unless (equal room *room*) (setf *room* room) (%refit))))

(defun %fill ()
  (let* ((wide (max 1 (car (%room))))
         (high (max 1 (cdr (%room))))
         (dpr (min 2 (max 1 (oget #j:window "devicePixelRatio"))))
         (style (oget *canvas* "style")))
    (setf *declared* :fill
          (oget *canvas* "className") (jsstring "lisp-graphics-fill")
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
    (%resize (screen-size (render-targets *graph*)))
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
  (lisp-graphics/client/skin::note-stream parsed))

(defun %uniforms-frame (parsed)
  (%flush)
  (accept-uniforms parsed))

(defun %rows-frame (parsed)
  (%flush)
  (accept-rows parsed))

(defun %instances (parsed)
  (%flush)
  (lisp-graphics/client/instances:accept-instances parsed))

(defun %draws (parsed)
  (%flush)
  (lisp-graphics/client/arrive:arrive-draws parsed)
  (lisp-graphics/client/skin::note-stream parsed))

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
LISP-GRAPHICS/CLIENT/LOADING bumps one counter from every recorder, so a frame where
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

(defvar *context-lost* nil)
(defun suspend-viewer ()
  "Stop the loop and disconnect this viewer while the world keeps running."
  (setf *context-lost* t)
  (lisp-graphics/client/net:hang-up)
  (say "WebGL context lost, waiting for restoration"))

(defun %tick (stamp)
  (when *context-lost* (return-from %tick nil))
  (handler-case (progn (note-start) (%place) (%flush) (lisp-graphics/client/trace:span ("frame") (draw (%seconds stamp)))
                       (lisp-graphics/client/skin::present-streams)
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
        (lisp-graphics/client/gl:watch-context
         *canvas* #'suspend-viewer
         (lambda () (when *context-lost* ((oget #j:window:location "reload")))))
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
        (lisp-graphics/client/dom:watch-dom)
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
        (say "lisp-graphics client up"))
    (error (e)
      (complain (concatenate 'string "the client did not start: "
                             (princ-to-string e))))))

(boot)
