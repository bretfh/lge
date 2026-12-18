(defpackage #:orrery
  (:use #:cl #-miser #:lge2/ecs/component #-miser #:lge2/ecs/iterate)
  #-miser
  (:local-nicknames (#:blob #:lge2/wire/blob)
                    (#:knob #:lge2/game/knob)
                    (#:game #:lge2/game/protocol)
                    (#:frame #:lge2/wire/frame)
                    (#:layout #:lge2/gl/layout)
                    (#:target #:lge2/gl/target)
                    (#:pass #:lge2/gl/pass)
                    (#:geometry #:lge2/gl/mesh)
                    (#:obj #:lge2/gl/obj)
                    (#:program #:lge2/gl/program)
                    (#:shader #:lge2/gl/shader)
                    (#:font #:lge2/gl/font)
                    (#:text #:lge2/gl/text)
                    (#:sound #:lge2/audio/sound)
                    (#:keymap #:lge2/game/keymap)
                    (#:wid #:lge2/ui/widget)
                    (#:uidraw #:lge2/ui/draw)
                    (#:ui #:lge2/ui/screen)
                    (#:world #:lge2/ecs/world)
                    (#:store #:lge2/ecs/store)
                    (#:sys #:lge2/ecs/system)
                    (#:view #:lge2/wire/view)
                    (#:scene #:lge2/wire/scene)
                    (#:m #:lge2/shared/math)
                    (#:s #:lge2/shared/scalar)
                    (#:sock #:lge2/serve/socket))
  (:documentation "Every part of the engine at once, in one picture.

The other three examples each show one thing: bounce is the smallest game there
is, flock is the ECS under load, stage is the 3D layer and the skin. This is the
one to point at, and the only claim it makes is that the parts compose -- a
simulation in component storage, drawn as instances of a mesh read off disk,
with sound, lettering, a menu and a keymap over it, and not a line of client
code anywhere.

WHAT EACH PART CONTRIBUTES, SINCE THE POINT IS THAT THEY ARE SEPARABLE:

  the ECS      three components and one system move the bodies. Nothing in
               lge2 knows they exist: the tick reads columns and packs rows,
               which is the only place the simulation touches the renderer.
  the loader   the mesh is examples/orrery/body.obj, read at setup under a
               declared layout. Every other mesh in this tree is generated,
               and a renderer that can only draw what this image generated is
               not a renderer.
  instancing   one draw call for every body. The vertex buffer is the shape and
               the instance row is what differs, which is the whole division.
  the sound    a chime when a body passes in front, thrown per body so the
               throttle counts them apart. The clip is a WAV this file builds
               out of arithmetic -- no audio file exists on this disk -- and it
               reaches the browser over HTTP because it is over the inline
               limit. No audio byte has ever been on the socket.
  the text     a HUD in the target's own pixels, wrapped by the engine, and a
               world-space label centred on the sun by measuring it.
  the widgets  a menu declared as data, laid out and hit-tested on the server.
               A press changes the simulation and the menu redeclares itself.
  the keymap   every key is bound to an action this file named. There is no
               event.code below DECLARE-KEYS.

THE SIMULATION IS SERVER-SIDE BECAUSE THIS GAME CHOSE THAT, AND THE ENGINE HAS
NO OPINION. What crosses the wire is a view, a draw list and the rows behind it.
A game that ran its bodies in the browser would send the same three things from
somewhere else, and nothing under src/ would know the difference.

Turn it while it runs:

  (orrery:knob :bodies 96)       repopulate the world
  (orrery:knob :rate 0.0)        stop time
  (orrery:knob :tilt 0.9)        steepen the orbits
  (orrery:chime)                 hear it on purpose
  (orrery:fly-by \"esdf\")         the same actions, one row left
  (orrery:reshade)               after editing a shader mixin")
  #+miser (:export #:body-count #:advance #:fly #:*chimes* #:*clock* #:input #:frame-matrices #:body-rows)
  #-miser
  (:export #:orrery #:knob #:reshade #:chime #:fly #:fly-by
           #:populate #:advance #:rows-bytes #:body-count
           #:hud-text #:menu-tree #:declare-menu #:pressed-at #:*last-press*
           #:view-frame #:draws-frame #:label-draws-frame #:hud-draws-frame
           #:wav-octets #:declare-sound #:frames
           #:lit #:body #:present #:panel #:hud #:label
           #:orbit #:place #:look))
(in-package #:orrery)

(defparameter *wide* 640
  "The offscreen target, in its own pixels. Twice stage's, because this picture
has more in it and a glyph is the same size either way.")
(defparameter *high* 360)
(defparameter *canvas-wide* 1280)
(defparameter *canvas-high* 720)

(defparameter *rate* 1.0
  "How fast the orrery runs. Zero is a still picture and everything else keeps
drawing, which is what a pause in a live engine should be.")
(defparameter *bodies* 64)
(defparameter *tilt* 0.42)
(defparameter *distance* 15.0)
(defparameter *eye-height* 5.5)
(defparameter *orbit* 0.22)
(defparameter *sun* 1.15
  "How big the thing in the middle is. It is the same mesh as everything else.")

(defvar *clock* 0.0)
(defvar *spin* 0.0)
(defvar *chimes* 0)
(defvar *sounding* t)

(defparameter +rings+ 5
  "How many orbits the bodies are shared out between. Rings rather than a cloud,
because a still picture of a cloud says nothing about whether it is moving and a
still picture of rings says which way.")

(defun %ring-radius (ring)
  (+ 2.6 (* 2.1 ring)))

(defun populate-rows (n add random-value)
  (funcall add 0.0 0.0 0.0 0.0 0 *sun* 1.0 0.86 0.42 1.0)
  (dotimes (i (max 0 (round n)))
    (let* ((ring (mod i +rings+))
           (radius (+ (%ring-radius ring) (funcall random-value 0.5))))
      (funcall add radius (/ 1.7 (max 0.9 (* radius 0.42)))
               (funcall random-value lge2/shared/scalar:+tau+)
               (* *tilt* (- (/ (float ring 1.0) +rings+) 0.4)) ring
               (+ 0.16 (* 0.05 (mod i 3)))
               (+ 0.45 (* 0.10 (mod i 4))) (+ 0.62 (* 0.08 (mod i 3)))
               (+ 0.80 (* 0.06 (mod i 5))) 0.0))))

(defun %crossed-p (was now)
  "Whether a body passed the near side of its orbit between two angles.

The near side and not any side, so a chime lines up with something the eye can
see happening. Compared on the wrapped angle rather than on a position, because
a position crosses back and forth whenever the arithmetic jitters and an angle
that has gone past a mark has gone past it."
  (and (> was now) (< now 1.0) (> was 5.2)))

(defun advance-columns (seconds count radius speed phase lean ring px py pz)
  (let ((crossed '())
        (outer (float (1- +rings+) 1.0))
        (step (float (* seconds *rate*) 1.0)))
    (declare (type single-float step))
    (dotimes (i count crossed)
        (let* ((was (aref phase i))
               (now (mod (+ was (* step (aref speed i))) lge2/shared/scalar:+tau+))
               (r (aref radius i)))
          (setf (aref phase i) now
                (aref px i) (* r (lge2/shared/scalar:cos* now))
                (aref py i) (* r (aref lean i) (lge2/shared/scalar:sin* now))
                (aref pz i) (* r (lge2/shared/scalar:sin* now)))
          (when (and (plusp r)
                     (= (aref ring i) outer)
                     (%crossed-p was now))
            (push i crossed))))))

(defparameter *step* 0.35)

(defun turn (dx)
  (incf *spin* (* 0.004 dx)))

(defun view-matrices ()
  (let* ((angle (+ (* *clock* *orbit*) *spin*))
         (eye (lge2/shared/math:v3 (* *distance* (lge2/shared/scalar:sin* angle))
                    *eye-height*
                    (* *distance* (lge2/shared/scalar:cos* angle))))
         (camera (lge2/shared/math:m4look-at eye (lge2/shared/math:v3 0.0 0.0 0.0) (lge2/shared/math:v3 0.0 1.0 0.0)))
         (projection (lge2/shared/math:m4perspective (lge2/shared/scalar:deg 48.0)
                                      (/ (float *wide* 1.0) (float *high* 1.0))
                                      0.1 200.0)))
    (values camera projection eye)))

(defun fly (action)
  "Move the camera or activate a menu action."
  (case action
    (:left (decf *spin* *step*))
    (:right (incf *spin* *step*))
    (:closer (knob :distance (max 4.0 (- *distance* 1.0))))
    (:further (knob :distance (min 40.0 (+ *distance* 1.0))))
    (:higher (knob :eye-height (+ *eye-height* 0.6)))
    (:lower (knob :eye-height (- *eye-height* 0.6)))
    (:run (%pressed "run"))
    (:sound (%pressed "sound")))
  action)

(defun %pressed (arg)
  "What a button does. Every one of them is visible in a still picture, which is
the only reason these four and not four others."
  (cond ((string= arg "run")
         (knob :rate (if (plusp *rate*) 0.0 1.0)))
        ((string= arg "sound")
         (setf *sounding* (not *sounding*))
         #+miser (unless *sounding* (lge2/offline:silence))
         (when *sounding* (chime :source "menu")))
        ((string= arg "more")
         (knob :bodies (min 512 (* 2 (max 4 *bodies*)))))
        ((string= arg "fewer")
         (knob :bodies (max 4 (floor *bodies* 2)))))
  #-miser (declare-menu))
