(defpackage #:lge2/client/target
  (:use #:cl #:jscl/ffi)
  (:import-from #:lge2/client/js #:+null+ #:complain #:say #:aget #:alen)
  (:import-from #:lge2/client/gl #:context #:constant #:constant-named
                #:viewport)
  (:documentation "Framebuffers on the card, held by name, and nothing that
knows what is drawn into one.

A TARGET NAMED \"screen\" IS THE DEFAULT FRAMEBUFFER AND BINDS TO +NULL+. Not
NIL. CL NIL reaches JS as the JSCL NIL object, which is an object, which is
truthy, so bindFramebuffer given NIL binds something that is not the canvas and
never returns to it: every pass after the first draws into a framebuffer nobody
can see, and nothing about that is an error. It is the same trap as the
transpose flag on uniformMatrix4fv, and it costs an afternoon in exactly the
same way.

EVERY FRAMEBUFFER IS ASKED WHETHER IT IS COMPLETE BEFORE IT IS KEPT, and one
that is not is dropped with its status in the message. horror-lge has
FRAMEBUFFER_COMPLETE in its enum table and calls checkFramebufferStatus nowhere,
so a target whose depth format the driver would not take drew nothing and said
nothing. The check is one call at declaration against a bug that has no other
symptom.

READING PIXELS BACK IS readPixels AND NOT toDataURL. A canvas handed to the
compositor has already been cleared by the time a screenshot asks for it, and a
compositor screenshot of a headless browser has told this project a black frame
was fine more than once. readPixels asks the framebuffer that was actually drawn
into, which is the only thing that answers the question.

SIZE ZERO MEANS THE CANVAS'S OWN, so a full-resolution target follows the window
and a fixed one does not. A screen target re-reads the canvas on every bind,
because the canvas is what it is and nothing here owns that number.")
  (:export #:add-target #:drop-target #:target-named #:targets #:names
           #:bind #:bind-screen #:bind-colour #:readback
           #:width-of #:height-of #:screenp #:screen-size
           #:fit-box #:fit-frame #:css-px #:take-targets))
(in-package #:lge2/client/target)

(defvar *targets* '())
(defvar *target-at* (new #j:Object)
  "A PROPERTY LOOKUP AND NOT A LIST WALK, like *LOCATIONS* below and for the same
measurement: read once per pass per frame, and ASSOC with STRING= walks the
alist and then the name a character at a time.")

(defun target-named (name)
  (let ((found (oget *target-at* name)))
    (if (eq found #j:undefined) nil found)))

(defun targets () *targets*)

(defvar *names-source* nil)
(defvar *names* nil)

(defun names ()
  "Read-only target names in declaration order, rebuilt with the registry."
  ;; Registry writes replace the list. Avoid MAPCAR and REVERSE per pass/frame.
  (unless (eq *names-source* *targets*)
    (setf *names* (reverse (mapcar #'car *targets*))
          *names-source* *targets*))
  *names*)

(defun screenp (target)
  (clbool (oget target "screen")))

(defun width-of (target) (oget target "width"))

(defun height-of (target) (oget target "height"))

(defun %size (want fallback)
  (if (plusp want) want fallback))

(defun %texture (width height format)
  "A colour texture of exactly WIDTH by HEIGHT in FORMAT.

texStorage2D and not texImage2D: immutable storage takes the sized internal
format alone, so there is no format-plus-type-plus-internal-format triple to get
wrong and no level that is silently the wrong size.

BOTH FILTERS AND BOTH WRAPS ARE SET. The default minification filter wants a
mipmap chain, and a texture with one level and that filter is INCOMPLETE: it
samples as solid black with no error anywhere. A present pass reading it looks
exactly like a world pass that drew nothing."
  (let* ((gl (context))
         (kind (constant :texture-2d))
         (tex ((oget gl "createTexture"))))
    ((oget gl "bindTexture") kind tex)
    ((oget gl "texStorage2D") kind 1 format width height)
    ((oget gl "texParameteri") kind (constant :texture-min-filter)
     (constant :nearest))
    ((oget gl "texParameteri") kind (constant :texture-mag-filter)
     (constant :nearest))
    ((oget gl "texParameteri") kind (constant :texture-wrap-s)
     (constant :clamp-to-edge))
    ((oget gl "texParameteri") kind (constant :texture-wrap-t)
     (constant :clamp-to-edge))
    ((oget gl "bindTexture") kind +null+)
    tex))

(defun %depth (width height)
  (let* ((gl (context))
         (kind (constant :renderbuffer))
         (rbo ((oget gl "createRenderbuffer"))))
    ((oget gl "bindRenderbuffer") kind rbo)
    ((oget gl "renderbufferStorage") kind (constant :depth-component24)
     width height)
    ((oget gl "bindRenderbuffer") kind +null+)
    rbo))

(defun %keep (name entry)
  (setf (oget *target-at* name) entry)
  (setf *targets* (cons (cons name entry)
                        (remove name *targets* :key #'car :test #'string=)))
  name)

(defun %screen (name canvas-width canvas-height)
  (let ((entry (new #j:Object)))
    (setf (oget entry "fbo") +null+
          (oget entry "colour") +null+
          (oget entry "depth") +null+
          (oget entry "width") canvas-width
          (oget entry "height") canvas-height
          (oget entry "screen") #j:true)
    (%keep name entry)))

(defun %fail (gl name status fbo tex rbo)
  ((oget gl "deleteFramebuffer") fbo)
  ((oget gl "deleteTexture") tex)
  (unless (eq rbo +null+) ((oget gl "deleteRenderbuffer") rbo))
  (complain (concatenate 'string "target " name
                         " is not a complete framebuffer; gl answers status "
                         (clstring (#j:String status))
                         ". Nothing was registered under that name, so a pass"
                         " naming it will say so rather than drawing into"
                         " nowhere"))
  nil)

(defun add-target (name width height colour depth screen
                   canvas-width canvas-height)
  "Declare NAME as somewhere to draw. COLOUR is a GL enum NAME, the way a
layout's field kind is. SCREEN says this is the default framebuffer, in which
case nothing is allocated at all.

Answers the name, or NIL when the framebuffer came back incomplete."
  (drop-target name)
  (if screen
      (%screen name canvas-width canvas-height)
      (let* ((gl (context))
             (w (%size width canvas-width))
             (h (%size height canvas-height))
             (tex (%texture w h (constant-named colour)))
             (rbo (if depth (%depth w h) +null+))
             (fbo ((oget gl "createFramebuffer")))
             (point (constant :framebuffer)))
        ((oget gl "bindFramebuffer") point fbo)
        ((oget gl "framebufferTexture2D") point (constant :color-attachment0)
         (constant :texture-2d) tex 0)
        (unless (eq rbo +null+)
          ((oget gl "framebufferRenderbuffer") point (constant :depth-attachment)
           (constant :renderbuffer) rbo))
        (let ((status ((oget gl "checkFramebufferStatus") point)))
          ((oget gl "bindFramebuffer") point +null+)
          (if (= status (constant :framebuffer-complete))
              (let ((entry (new #j:Object)))
                (setf (oget entry "fbo") fbo
                      (oget entry "colour") tex
                      (oget entry "depth") rbo
                      (oget entry "width") w
                      (oget entry "height") h
                      (oget entry "screen") #j:false)
                (say (concatenate 'string "target ok: " name))
                (%keep name entry))
              (%fail gl name status fbo tex rbo))))))

(defun drop-target (name)
  "Delete the target called NAME and everything it owns.

Actually delete them. A target is recreated whenever the graph is resent, and
resending the graph is how this engine is meant to be used, so a framebuffer
leaked per resend is a leak per keystroke. The screen target owns nothing and
deleting the default framebuffer is not a thing, so it is only forgotten."
  (let ((entry (target-named name)))
    (when entry
      (unless (screenp entry)
        (let ((gl (context)))
          ((oget gl "deleteFramebuffer") (oget entry "fbo"))
          ((oget gl "deleteTexture") (oget entry "colour"))
          (unless (eq (oget entry "depth") +null+)
            ((oget gl "deleteRenderbuffer") (oget entry "depth")))))
      (setf *targets* (remove name *targets* :key #'car :test #'string=))
      ((oget #j:Reflect "deleteProperty") *target-at* (jsstring name))
      name)))

(defun bind-screen ()
  ((oget (context) "bindFramebuffer") (constant :framebuffer) +null+))

(defun screen-size (targets)
  "The size the graph declares for the canvas, or NIL for whatever it already is.

THE SCREEN TARGET IS THE CANVAS and its declared size is the canvas's size. That
is why a game no longer sends a CONFIG frame: canvas width and height were the
only fields in it that meant anything to a game with a render graph, and they
were already being declared here under another name. A screen target left at zero
means the page decides, which is what a game that does not care should say."
  (dotimes (i (alen targets) nil)
    (let ((tg (aget targets i)))
      (when (and (clbool (oget tg "screen"))
                 (plusp (oget tg "width"))
                 (plusp (oget tg "height")))
        (return (cons (oget tg "width") (oget tg "height")))))))

(defun %dpr ()
  (let ((r (oget #j:window "devicePixelRatio"))) (if (> r 0) r 1)))

(defun css-px (n)
  "N as a CSS length, as a string the browser will take.

JSSTRING AND NOT A CL STRING, WHICH IS THE WHOLE OF THIS FUNCTION. A CL string
handed to a DOM property arrives as a JSCL object rather than text, so the
browser drops the declaration in silence: style.width read back empty and the
canvas stayed at its attribute size, which is the framebuffer and is larger than
the window by design. A body that hides its overflow then shows the middle of it
-- at two device pixels to the CSS pixel, twice the intended size and cropped,
which reads as a camera zoomed in on nothing. Every other DOM string here is
already wrapped; this was the one that was not."
  (jsstring (concatenate 'string (princ-to-string n) "px")))

(defun fit-box (size)
  "The largest box with SIZE's aspect that fits the window, in CSS pixels.

WHAT THE PLAYER SEES, AND IT IS NOT A WHOLE MULTIPLE OF ANYTHING. It used to be
the framebuffer too, floored to a multiple, and the cost was a picture whose
size stepped: 320 by 180 fits a 1920 by 955 window five times and not six, so a
fifth of the width was black, while the same page on a machine that landed near
a step filled it. Worse, the floor was at one, so a window smaller than the
declared size got a canvas bigger than itself, and a body that hides its
overflow showed the middle of it magnified with nothing to say so.

WHOLE CSS PIXELS, AND THAT IS NOT TIDINESS. This is written into style.width as
a string with px after it, and a browser drops a declaration it cannot parse
without a word to anyone -- so a fractional number that printed in any notation
but plain decimal left the canvas at its attribute size, which is the
framebuffer, which is LARGER than the window and cropped by the body that hides
its overflow. Measured: a 1920 by 955 window kept a 1920 by 1080 canvas and the
bottom eighth of the picture was simply not on screen.

Never zero: a tab being restored reports nothing, and zero here divides by it."
  (let* ((wide (oget #j:window "innerWidth"))
         (high (oget #j:window "innerHeight"))
         (k (min (/ (max 1 wide) (car size)) (/ (max 1 high) (cdr size)))))
    (cons (max 1 (floor (* k (car size)))) (max 1 (floor (* k (cdr size)))))))

(defun fit-frame (size)
  "The framebuffer for a declared screen SIZE: the smallest whole multiple of it
that covers FIT-BOX, in device pixels.

A WHOLE MULTIPLE, BECAUSE THE PICTURE IS MADE OF HARD PIXELS. A game drawing at
320 by 180 is magnified by NEAREST, and a magnification of four and a half is a
picture in which every other pixel is a different width. That magnification is
still exact. What is left over is the step from this framebuffer to the box it
is shown in, and rounding UP makes that step a reduction -- always more pixels
into fewer, never fewer into more, so the fractional part is a downscale of an
already-sharp image rather than the uneven widths this rule exists to prevent.
It costs the fragments between one multiple and the next, on a textured quad."
  (let* ((box (fit-box size))
         (k (max 1 (ceiling (/ (* (%dpr) (car box)) (car size))))))
    (cons (* k (car size)) (* k (cdr size)))))

(defun bind (name canvas-width canvas-height)
  "Bind the target called NAME and set the viewport to its size. Answers the
target, or NIL and a complaint naming it.

THE VIEWPORT MOVES WITH THE BINDING. A half-resolution target bound without one
draws into its bottom-left quarter and the present pass magnifies that quarter,
which reads as a camera that is suddenly wrong rather than as a viewport that
was never set."
  (let ((entry (target-named name)))
    (cond ((null entry)
           (complain (concatenate 'string "a pass names target " name
                                  ", which this client does not hold; the pass"
                                  " was skipped rather than drawn into"
                                  " whatever was bound"))
           nil)
          ((screenp entry)
           (setf (oget entry "width") canvas-width
                 (oget entry "height") canvas-height)
           (bind-screen)
           (viewport canvas-width canvas-height)
           entry)
          (t ((oget (context) "bindFramebuffer") (constant :framebuffer)
              (oget entry "fbo"))
             (viewport (oget entry "width") (oget entry "height"))
             entry))))

(defun bind-colour (name unit)
  "Bind the colour texture of NAME to texture UNIT, so a later pass can sample
what an earlier one drew. The screen target has no texture and answers NIL."
  (let ((entry (target-named name)))
    (cond ((or (null entry) (screenp entry)) nil)
          (t (let ((gl (context)))
               ((oget gl "activeTexture") (+ (constant :texture0) unit))
               ((oget gl "bindTexture") (constant :texture-2d)
                (oget entry "colour"))
               t)))))

(defun readback (name canvas-width canvas-height)
  "The pixels of NAME, RGBA, one byte a channel, bottom row first.

readPixels and not toDataURL. Answers a Uint8Array of width times height times
four, or NIL when there is no such target."
  (let ((entry (bind name canvas-width canvas-height)))
    (when entry
      (let* ((gl (context))
             (w (oget entry "width"))
             (h (oget entry "height"))
             (pixels (new #j:Uint8Array (* w h 4))))
        ((oget gl "readPixels") 0 0 w h (constant :rgba)
         (constant :unsigned-byte) pixels)
        pixels))))

(defvar *target-specs* '())

(defun %target-spec (tg canvas-width canvas-height)
  (list (oget tg "width") (oget tg "height") (clstring (oget tg "colour"))
        (clbool (oget tg "depth")) (clbool (oget tg "screen"))
        (if (plusp (oget tg "width")) 0 canvas-width)
        (if (plusp (oget tg "height")) 0 canvas-height)))

(defun take-targets (targets canvas-width canvas-height)
  (let ((wanted '()))
    (dotimes (i (alen targets))
      (let ((tg (aget targets i)))
        (push (cons (clstring (oget tg "name")) (%target-spec tg canvas-width canvas-height))
              wanted)))
    (dolist (name (names))
      (let ((now (assoc name wanted :test #'string=))
            (had (assoc name *target-specs* :test #'string=)))
        (unless (and now had (equal (cdr now) (cdr had)))
          (drop-target name))))
    (dotimes (i (alen targets))
      (let* ((tg (aget targets i))
             (name (clstring (oget tg "name"))))
        (unless (target-named name)
          (add-target name
                      (oget tg "width") (oget tg "height")
                      (clstring (oget tg "colour"))
                      (clbool (oget tg "depth"))
                      (clbool (oget tg "screen"))
                      canvas-width canvas-height))))
    (setf *target-specs* wanted)))
