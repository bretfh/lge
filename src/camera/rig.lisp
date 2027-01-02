(defpackage #:lisp-graphics/camera/rig
  (:use #:cl)
  (:import-from #:lisp-graphics/shared/scalar #:wrap-angle #:clamp)
  (:import-from #:lisp-graphics/shared/look #:orbit)
  (:local-nicknames (#:view #:lisp-graphics/wire/view))
  (:documentation "A camera: a pivot, a yaw and pitch about it, and a boom out behind.

ONE RIG IS EVERY CAMERA A GAME HAS ASKED FOR. First person is a rig whose boom
is zero. A third-person orbit is the same rig with a boom, held off walls by the
ray the game hands TICK!, and swung back behind a walking body by FOLLOW!. Over
the shoulder is a rig with a SHOULDER, which slides the eye sideways in the
camera's own frame so the pivot stays on the body, and a RISE, which lifts it
the same way. A chase camera is a rig with a rise whose yaw the game turns toward
a vehicle's heading every tick; a showroom is a rig
whose yaw the game turns by the clock. None of these is a mode. They are the
same handful of numbers set differently.

THE GAME HOLDS THE RIG; THE ENGINE ONLY KNOWS HOW ONE BEHAVES. A rig is a value
in a session, a component, or a REPL variable. Nothing here keeps a registry of
them or decides whose camera is whose. A game that wants a camera nothing here
describes still sends any view it likes, and the page draws it.

THE FRAME CARRIES THE POSE, NOT THE MATRIX. FRAME sends the pivot, yaw, pitch,
boom, shoulder and rise, and the page builds the matrix with LISP-GRAPHICS/SHARED/LOOK:ORBIT,
the same function this side would have used. So the page can finish a pose the
server has not seen yet -- the server's yaw and pitch plus every look sent
since -- and the eye still swings about the pivot at the boom's length instead
of turning in place. A boom smuggled into the projection matrix did that too,
and nothing could read it back out.

THE BEHAVIOURS ARE THE ONES WORLD OF WARCRAFT SHIPPED, because two games built
them by hand from its numbers and the third copied the second. Look turns by a
fixed angle per pointer count, pitch clamped just short of straight up and down.
The wheel moves a wanted distance a notch at a time and the boom glides to it at
GLIDE per second. A wall between pivot and eye pulls the boom in at once and
lets it out at EASE-OUT, so the picture never shows the inside of a wall and
never pops back. Swing-back starts only when the held movement changes, takes
longer the further round the camera is, eases on a cosine, and stops the moment
a button is held, so a player looking at something keeps looking at it.

The ray is (lambda (x y z dx dy dz far)) answering the distance to the first
thing along it, or NIL. Terrain, props and triangle soups are the game's; the
rig asks one question of them.

ITS PARTNER ON THE PAGE IS LISP-GRAPHICS/CLIENT/CARRY. A game sends a CARRY frame saying
where its player stands, how fast it runs, backs and turns, how it jumps, and
which rows of which draws are that player; the page then moves the pivot, the
body and its shadow from the keys held this frame, so walking answers the key
and not the round trip. The rig decides where the camera is; carry decides
where the page believes the player is until the server says.")
  (:export #:rig #:make-rig #:copy-rig #:rig-p
           #:rig-x #:rig-y #:rig-z #:rig-yaw #:rig-pitch #:rig-per
           #:rig-pitch-lo #:rig-pitch-hi #:rig-want #:rig-zoom #:rig-boom
           #:rig-zoom-lo #:rig-zoom-hi #:rig-notch #:rig-glide #:rig-ease-out
           #:rig-shoulder #:rig-rise #:rig-lift #:rig-clearance #:rig-returning
           #:look! #:zoom! #:place! #:follow! #:tick! #:direction #:eye
           #:frame #:steer))
(in-package #:lisp-graphics/camera/rig)

(defstruct rig
  "Camera pivot, orientation, zoom and follow state for one view."
  (x 0.0) (y 0.0) (z 0.0)
  (yaw 0.0) (pitch -0.4)
  (per 0.003) (pitch-lo -1.553) (pitch-hi 1.553)
  (want 15.0) (zoom 15.0) (boom nil)
  (zoom-lo 0.0) (zoom-hi 35.0) (notch 1.0) (glide 8.33) (ease-out 6.0)
  (shoulder 0.0) (rise 0.0) (lift nil) (clearance 0.3)
  (returning nil) (input nil))

(setf (documentation 'make-rig 'function) "Create a camera rig. Set :WANT and :ZOOM to the same distance to start there without gliding."
      (documentation 'copy-rig 'function) "Make a shallow copy of the camera rig."
      (documentation 'rig-p 'function) "True if the object is a camera rig."
      (documentation 'rig-x 'function) "World X coordinate of the camera pivot."
      (documentation 'rig-y 'function) "World Y coordinate of the camera pivot after height smoothing."
      (documentation 'rig-z 'function) "World Z coordinate of the camera pivot."
      (documentation 'rig-yaw 'function) "Horizontal angle in radians. At zero the boom points toward positive Z."
      (documentation 'rig-pitch 'function) "Vertical angle in radians. Negative pitch raises the eye above the pivot."
      (documentation 'rig-per 'function) "Radians of yaw or pitch per pointer count in LOOK!."
      (documentation 'rig-pitch-lo 'function) "Minimum pitch in radians allowed by LOOK!."
      (documentation 'rig-pitch-hi 'function) "Maximum pitch in radians allowed by LOOK!."
      (documentation 'rig-want 'function) "Target zoom distance in world units, adjusted by ZOOM!."
      (documentation 'rig-zoom 'function) "Current zoom distance in world units before wall avoidance."
      (documentation 'rig-boom 'function) "Distance along the boom after wall avoidance. NIL uses the current zoom."
      (documentation 'rig-zoom-lo 'function) "Minimum target distance in world units allowed by ZOOM!."
      (documentation 'rig-zoom-hi 'function) "Maximum target distance in world units allowed by ZOOM!."
      (documentation 'rig-notch 'function) "Change in target distance in world units per wheel notch."
      (documentation 'rig-glide 'function) "Maximum zoom speed in world units per second."
      (documentation 'rig-ease-out 'function) "Exponential rate per second at which the boom extends after clearing a wall."
      (documentation 'rig-shoulder 'function) "Sideways offset of the boom in world units along the camera's right axis."
      (documentation 'rig-rise 'function) "Upward offset of the boom in world units along the camera's up axis."
      (documentation 'rig-lift 'function) "Pivot height adjustment rate per second. NIL makes PLACE! follow Y immediately."
      (documentation 'rig-clearance 'function) "Gap in world units that TICK! leaves between the eye and a ray hit."
      (documentation 'rig-returning 'function) "Swing-back state as (YAW-OFFSET DURATION ELAPSED) in radians and seconds, or NIL when idle.")

(defun look! (rig dx dy)
  "Turn RIG by mouse movement DX, DY in counts."
  (setf (rig-yaw rig) (wrap-angle (- (rig-yaw rig) (* dx (rig-per rig))))
        (rig-pitch rig) (clamp (- (rig-pitch rig) (* dy (rig-per rig)))
                               (rig-pitch-lo rig) (rig-pitch-hi rig)))
  rig)

(defun zoom! (rig notches)
  "Move the wanted distance by NOTCHES of the wheel. TICK! glides to it."
  (setf (rig-want rig) (clamp (+ (rig-want rig) (* notches (rig-notch rig)))
                              (rig-zoom-lo rig) (rig-zoom-hi rig)))
  rig)

(defun place! (rig x y z dt)
  "Put the pivot at X, Y, Z, usually the head of the body it follows. Call every frame."
  (setf (rig-x rig) x
        (rig-z rig) z
        (rig-y rig) (if (rig-lift rig)
                        (+ (rig-y rig) (* (- y (rig-y rig)) (min 1.0 (* dt (rig-lift rig)))))
                        y))
  rig)

(defun follow! (rig facing dt buttons held)
  "Swing back behind a body facing FACING when its movement starts. BUTTONS is 0 and HELD lists its movement keys."
  (let ((input (cons buttons held))
        (offset (wrap-angle (- (rig-yaw rig) facing))))
    (cond ((or (/= 0 buttons) (null held))
           (setf (rig-returning rig) nil))
          ((and (not (equal input (rig-input rig))) (> (abs offset) 0.001))
           (setf (rig-returning rig) (list offset (clamp (/ (abs offset) pi) 0.1 2.0) 0.0))))
    (let ((returning (rig-returning rig)))
      (when returning
        (destructuring-bind (from span elapsed) returning
          (let* ((elapsed (min span (+ elapsed dt)))
                 (k (/ (- 1.0 (cos (* pi (/ elapsed span)))) 2.0)))
            (setf (rig-yaw rig) (wrap-angle (+ facing (* from (- 1.0 k))))
                  (rig-returning rig) (and (< elapsed span) (list from span elapsed)))))))
    (setf (rig-input rig) input)
    rig))

(defun direction (rig)
  "Unit X, Y, Z from the pivot to the eye."
  (let ((yaw (rig-yaw rig)) (pitch (rig-pitch rig)))
    (values (* (sin yaw) (cos pitch)) (- (sin pitch)) (* (cos yaw) (cos pitch)))))

(defun %origin (rig)
  (let ((yaw (rig-yaw rig)) (pitch (rig-pitch rig))
        (shoulder (rig-shoulder rig)) (rise (rig-rise rig)))
    (values (+ (rig-x rig) (* shoulder (cos yaw)) (* rise (sin pitch) (sin yaw)))
            (+ (rig-y rig) (* rise (cos pitch)))
            (+ (rig-z rig) (- (* shoulder (sin yaw))) (* rise (sin pitch) (cos yaw))))))

(defun tick! (rig dt &optional ray)
  "Advance zoom by DT. RAY keeps the eye out of walls: called with an origin, a direction and a reach, it answers a distance or NIL."
  (let* ((want (rig-want rig))
         (step (* (rig-glide rig) dt))
         (zoom (+ (rig-zoom rig) (clamp (- want (rig-zoom rig)) (- step) step)))
         (gap (rig-clearance rig))
         (hit (if ray
                  (multiple-value-bind (ox oy oz) (%origin rig)
                    (multiple-value-bind (dx dy dz) (direction rig)
                      (let ((d (funcall ray ox oy oz dx dy dz (+ zoom gap))))
                        (if d (clamp (- d gap) 0.0 zoom) zoom))))
                  zoom))
         (boom (or (rig-boom rig) hit)))
    (setf (rig-zoom rig) zoom
          (rig-boom rig) (if (or (< hit boom) (>= boom (- zoom 1.0e-3)))
                             hit
                             (min hit (+ boom (* (- hit boom) (- 1.0 (exp (- (* (rig-ease-out rig) dt))))))))))
  rig)

(defun eye (rig)
  "X, Y, Z of the eye."
  (let ((boom (or (rig-boom rig) (rig-zoom rig))))
    (multiple-value-bind (ox oy oz) (%origin rig)
      (multiple-value-bind (dx dy dz) (direction rig)
        (values (+ ox (* boom dx)) (+ oy (* boom dy)) (+ oz (* boom dz)))))))

(defun frame (rig projection &key seq drift blend)
  "The view to send to a browser for RIG through PROJECTION."
  (let ((boom (or (rig-boom rig) (rig-zoom rig)))
        (x (rig-x rig)) (y (rig-y rig)) (z (rig-z rig)))
    (view:view :projection projection
               :camera (orbit x y z (rig-yaw rig) (rig-pitch rig) boom (rig-shoulder rig) (rig-rise rig))
               :eye (vector x y z) :drift drift
               :yaw (rig-yaw rig) :pitch (rig-pitch rig) :seq seq
               :boom boom :shoulder (rig-shoulder rig) :rise (rig-rise rig) :blend blend)))

(defun steer (rig)
  "What a page needs to turn RIG itself between frames."
  (view:steer :yaw-per-count (- (rig-per rig)) :pitch-per-count (- (rig-per rig))
              :pitch-min (rig-pitch-lo rig) :pitch-max (rig-pitch-hi rig)))
