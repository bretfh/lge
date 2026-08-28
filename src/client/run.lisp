(defpackage #:lge2/client/run
  (:use #:cl #:jscl/ffi)
  (:import-from #:lge2/client/js #:element #:say #:complain #:aget #:alen
                #:+true+ #:+null+)
  (:import-from #:lge2/client/net #:connect #:on #:send)
  (:import-from #:lge2/client/gl #:init #:context #:add-program #:clear
                #:viewport #:set-1f)
  (:import-from #:lge2/client/target #:add-target #:readback)
  (:import-from #:lge2/client/render #:accept-graph #:accept-mesh
                #:accept-unmesh #:accept-view #:accept-draws #:frame #:graph-p
                #:accept-texture #:accept-untexture #:accept-uniforms)
  (:import-from #:lge2/client/audio #:accept-sounds #:accept-play #:accept-eye)
  (:import-from #:lge2/client/skin #:accept-skeleton #:accept-pose)
  (:import-from #:lge2/client/sprite #:draw-quads)
  (:import-from #:lge2/client/target #:screen-size)
  (:import-from #:lge2/wire/shaders #:shaders-programs)
  (:import-from #:lge2/wire/render #:render-targets)
  (:import-from #:lge2/wire/handshake #:ready)
  (:import-from #:lge2/client/input #:send-look #:watch-input #:accept-grab)
  (:import-from #:lge2/wire/view #:look)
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
(defvar *clear* '(0.05 0.05 0.07))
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
opened is a frame drawn out of whatever had arrived by then. Four is a few
sixtieths of a second and is not a wait anybody notices.")

(defun %apply-shaders (parsed)
  (let ((programs (shaders-programs parsed)))
    (dotimes (i (alen programs))
      (let* ((p (aget programs i))
             (name (clstring (oget p "name"))))
        (add-program name (oget p "vertex") (oget p "fragment")
                     (oget p "uniforms"))
        (say (concatenate 'string "program ok: " name))))
    (setf *ready* t)))

(defun %resize (size)
  "Size the canvas to what the graph declared, if it declared one.

A 3D game used to have to send the sprite path's CONFIG frame, with its program
and shape fields filled in with empty strings it did not mean, because the canvas
size was the one thing in it a render graph still needed and there was nowhere
else to put it. There is now: the screen target is the canvas."
  (when size
    (setf *width* (car size)
          *height* (cdr size)
          (oget *canvas* "width") (car size)
          (oget *canvas* "height") (cdr size))
    (viewport (car size) (cdr size))))

(defun %flush ()
  "Apply whatever is parked, if there is a context to apply it to."
  (when (context)
    (let ((waiting *parked-shaders*))
      (when waiting
        (setf *parked-shaders* nil)
        (%apply-shaders waiting)))
    (let ((waiting *parked-render*))
      (when waiting
        (setf *parked-render* nil)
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
  (accept-texture parsed))

(defun %untexture (parsed)
  (%flush)
  (accept-untexture parsed))

(defun %skeleton (parsed)
  (%flush)
  (accept-skeleton parsed))

(defun %pose (parsed)
  (%flush)
  (accept-pose parsed))

(defun %view (parsed)
  "Where it is seen from and where the ears are: the eye is already on this one."
  (%flush)
  (accept-view parsed)
  (accept-eye parsed))

(defun %uniforms-frame (parsed)
  (%flush)
  (accept-uniforms parsed))

(defun %draws (parsed)
  (%flush)
  (accept-draws parsed))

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

(defun %sample (pixels count step)
  "How many of every STEP-th pixel of COUNT are not black, and how bright the
brightest channel among them was, as a two element list.

A grid and not every pixel. A full-screen readback is two million bytes and a
per-byte loop in cross-compiled Lisp over that is seconds; every sixteenth pixel
is a few thousand reads and answers the only question a harness has, which is
whether anything was drawn at all."
  (let ((lit 0) (seen 0) (top 0))
    (loop :for i :from 0 :below count :by step
          :do (let* ((at (* i 4))
                     (r (aget pixels at))
                     (g (aget pixels (+ at 1)))
                     (b (aget pixels (+ at 2)))
                     (high (max r (max g b))))
                (setf seen (+ seen 1))
                (when (> high 8) (setf lit (+ lit 1)))
                (when (> high top) (setf top high))))
    (list lit seen top)))

(defun %number (x)
  (clstring (#j:String x)))

(defun give-back ()
  "What is actually on the canvas, read off the framebuffer, in the DOM, and the
socket shut.

readPixels and not toDataURL. A compositor screenshot of a headless browser is
unreliable and has told this project a black frame was fine more than once; the
framebuffer itself is the only thing that knows."
  (setf *given-back* t)
  (let* ((w (oget *canvas* "width"))
         (h (oget *canvas* "height"))
         (pixels (readback "screen" w h)))
    (if (eq pixels nil)
        (complain "there is no screen target to read back")
        (let* ((found (%sample pixels (* w h) 16))
               (text (concatenate 'string (%number w) "x" (%number h)
                                  " lit " (%number (first found))
                                  "/" (%number (second found))
                                  " max " (%number (third found)))))
          (say (concatenate 'string "readback " text))
          (let ((box (element "readback")))
            (unless (or (eq box nil) (eq box +null+))
              (setf (oget box "textContent") (jsstring text))))
          (setf (oget #j:document "title")
                (jsstring (concatenate 'string "READBACK-" text))))))
  (let ((socket (lge2/client/net:socket)))
    (unless (or (eq socket nil) (eq socket +null+))
      ((oget socket "close")))))

(defun %seconds (stamp)
  (let ((was *last*))
    (setf *last* stamp)
    (if (null was) 0.0 (min 0.1 (/ (- stamp was) 1000.0)))))

(defun %drew-something ()
  (and *ready* (>= *drawn* +settle+) (or (plusp *count*) (graph-p))))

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
  (handler-case (progn (%flush) (draw (%seconds stamp)) (send-look) (%say-ready))
    (error (e) (complain (concatenate 'string "the frame threw: "
                                      (princ-to-string e)))))
  (if (and *readback* (not *given-back*) (%drew-something))
      (handler-case (give-back)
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
        (on "uniforms" #'%uniforms-frame)
        (on "draws" #'%draws)
        (on "grab" #'accept-grab)
        (on "sounds" #'accept-sounds)
        (on "play" #'accept-play)
        (connect)
        (watch-input *canvas*)
        (#j:requestAnimationFrame #'%tick)
        (say "lge2 client up"))
    (error (e)
      (complain (concatenate 'string "the client did not start: "
                             (princ-to-string e))))))

(boot)
