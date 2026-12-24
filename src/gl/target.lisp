(defpackage #:lisp-graphics/gl/target
  (:use #:cl)
  (:local-nicknames (#:d #:lisp-graphics/data)
                    (#:registry #:lisp-graphics/gl/registry))
  (:documentation "Somewhere to draw, declared in the image and sent as a frame.

THE DEFAULT FRAMEBUFFER IS A DECLARED TARGET NAMED \"screen\", REGISTERED BY
THIS MODULE AND NOT BY ANY GAME. That is the whole point of the file. A pass
always names a target, so the client binds a framebuffer by name and never
carries a branch for the case of no target at all -- and a special case in the
one place every pass goes through is a special case in every pass. \"screen\"
has zero width and height, meaning whatever the canvas is; its colour format
and depth describe what the context was created with rather than something this
image chose. It cannot be forgotten, because a pass naming a target that is not
declared does not register, and dropping the one target every pass ends at
would unregister the whole graph.

A FORMAT IS A GL ENUM NAME AND NOT A NUMBER, the way a layout's field kind is.
The client reads the number off the context once, because on a
WebGL2RenderingContext these are prototype getters; the server never holds one.
The legal set is written down here so that a typo is an error at declaration
rather than an incomplete framebuffer at the first bind.")
  (:export #:target #:deftarget #:targets #:named #:forget
           #:name #:width #:height #:colour #:depth #:screenp
           #:+screen+ #:+colours+ #:colour-gl #:wire))
(in-package #:lisp-graphics/gl/target)

(defvar *targets* (d:table))

(defparameter +screen+ "screen"
  "The name of the default framebuffer, so nothing has to spell it.")

(defparameter +colours+
  '((:rgba8 "RGBA8")
    (:rgb8 "RGB8")
    (:r8 "R8")
    (:rgba16f "RGBA16F")
    (:rgba32f "RGBA32F")
    (:r11f-g11f-b10f "R11F_G11F_B10F"))
  "Every colour format a target may have, as (keyword gl-enum). A target naming
one that is not here does not register.")

(defun colour-gl (colour)
  (let ((found (assoc colour +colours+)))
    (unless found
      (error "~s is not a colour format; it must be one of ~{~a~^ ~}"
             colour (mapcar #'first +colours+)))
    (second found)))

(defclass target ()
  ((name :initarg :name :reader name)
   (width :initarg :width :reader width)
   (height :initarg :height :reader height)
   (colour :initarg :colour :reader colour)
   (depth :initarg :depth :reader depth))
  (:documentation "One framebuffer, as the client will be told about it.

WIDTH AND HEIGHT OF ZERO MEAN THE CANVAS'S OWN, and are what the client
resizes with the window. A fixed size is a fixed size and does not follow the
canvas, which is what an internal render target for a low-resolution pass
wants."))

(defmethod print-object ((tg target) stream)
  (print-unreadable-object (tg stream :type t)
    (format stream "~a ~dx~d ~a~:[~; depth~]"
            (name tg) (width tg) (height tg) (colour-gl (colour tg))
            (depth tg))))

(defun named (name)
  (d:at (d:all *targets*) name))

(defun targets ()
  (sort (d:vals (d:all *targets*)) #'string< :key #'name))

(defun screenp (target)
  (string= +screen+ (name target)))

(defun target (name &key (width 0) (height 0) (colour :rgba8) (depth t)
                      &allow-other-keys)
  "Declare NAME as somewhere to draw, WIDTH by HEIGHT, in COLOUR, with or
without DEPTH. Zero for either dimension means the canvas's own.

Answers the name, as every registering function here does.

The notification goes out after the KEEP! and not before, so a listener that
resends looks NAME up and finds the size and format just declared. A target
whose colour format or size is refused never reaches the KEEP! and notifies
nothing."
  (colour-gl colour)
  (unless (and (integerp width) (integerp height) (<= 0 width) (<= 0 height))
    (error "target ~a is ~s by ~s; a size is two non-negative whole numbers, ~
            and zero means the canvas"
           name width height))
  (d:keep! *targets* name
           (make-instance 'target :name name :width width :height height
                                  :colour colour :depth (and depth t)))
  (registry:changed :target name)
  name)

(defmacro deftarget (name &body options)
  `(target ,name ,@options))

(defun forget (name)
  "Drop the target called NAME. It will not drop \"screen\": every pass ends at
a declared target, and taking away the one every graph ends at would leave every
pass naming something that is not there.

A refusal notifies nothing, because a refusal changed nothing: the error is
signalled before the DROP! and \"screen\" is still there afterwards, exactly as
it was."
  (when (string= +screen+ name)
    (error "the default framebuffer cannot be forgotten. Every pass names a ~
            target and ~a is the one a pass names when it means the canvas"
           +screen+))
  (d:drop! *targets* name)
  (registry:changed :target name))

(defun wire (target)
  "TARGET as the client will be told about it."
  (let ((table (make-hash-table :test 'equal)))
    (setf (gethash "name" table) (name target)
          (gethash "width" table) (width target)
          (gethash "height" table) (height target)
          (gethash "colour" table) (colour-gl (colour target))
          (gethash "depth" table) (depth target)
          (gethash "screen" table) (screenp target))
    table))

(target +screen+ :width 0 :height 0 :colour :rgba8 :depth t)
