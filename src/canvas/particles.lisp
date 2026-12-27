(in-package #:lisp-graphics/canvas)

(export '(particle-presets particle-fields make-particles read-particles particles-form map-particles particles))

(defstruct (emitter (:constructor emitter (options))) options)

(defparameter *particle-defaults*
  '((:smoke  :rate 30  :life 4   :size 20 :width 28  :speed 70  :angle 0   :spread 22 :wind 16 :gravity -8  :start #x8595ad :end #xe0edf5)
    (:fire   :rate 180 :life 6/5 :size 22 :width 85  :speed 170 :angle 0   :spread 16 :wind 0  :gravity -55 :start #xfff6ac :end #xe83310)
    (:rain   :rate 220 :life 3/2 :size 2  :width 940 :speed 480 :angle 180 :spread 4  :wind 80 :gravity 75  :start #xcde9ff :end #x5083b4)
    (:sparks :rate 92  :life 8/5 :size 3  :width 12  :speed 390 :angle 0   :spread 96 :wind 0  :gravity 520 :start #xfff9ba :end #xff6122)))

(defparameter *particle-fields*
  '((:rate "Rate" 1 300 1 "/s")
    (:life "Lifetime" 1/10 8 1/10 "s")
    (:width "Width" 0 1600 2 "px")
    (:speed "Speed" 0 1200 5 "px/s")
    (:angle "Angle" -180 180 1 "deg")
    (:spread "Spread" 0 360 1 "deg")
    (:wind "Wind" -600 600 2 "px/s")
    (:gravity "Gravity" -1200 1200 5 "px/s2")
    (:size "Size" 1/2 100 1/2 "px")
    (:seed "Seed" 0 999999 1 "")))

(defun particle-presets ()
  "The preset names accepted by MAKE-PARTICLES, in display order."
  (mapcar #'first *particle-defaults*))

(defun particle-fields ()
  "Emitter numeric controls, each (KEY LABEL MINIMUM MAXIMUM STEP UNIT)."
  (copy-tree *particle-fields*))

(defun make-particles (&rest options)
  "Make a particle emitter with :PRESET :SMOKE, :FIRE, :RAIN or :SPARKS and optional settings.
Use :RATE per second, :LIFE seconds, :WIDTH pixels, :SPEED pixels/second,
:ANGLE clockwise degrees from up, :SPREAD degrees, :WIND horizontal pixels/second,
:GRAVITY downward pixels/second squared, :SIZE pixels, :START and :END RGB integers,
and :SEED for repeatable variation. PARTICLES-FORM returns all the settings."
  (let* ((preset (getf options :preset :smoke))
         (defaults (or (assoc preset *particle-defaults*) (error "Unknown particle preset ~S" preset)))
         (settings (list* :preset preset :seed 1 (copy-list (rest defaults)))))
    (loop for (key value) on options by #'cddr
          for field = (assoc key *particle-fields*)
          unless (cond ((eq key :preset) (eq preset value))
                       ((member key '(:start :end)) (typep value '(unsigned-byte 24)))
                       (field (and (realp value) (<= (third field) value (fourth field))
                                   (or (not (eq key :seed)) (integerp value)))))
            do (error "Invalid particle setting ~S = ~S" key value)
          do (setf (getf settings key) value))
    (emitter settings)))

(defun read-particles (file)
  "Read a .particles file or stream as an emitter. Only settings are stored."
  (apply #'make-particles (resource:read-data file)))

(defun particle-source (source)
  (let ((value (if (emitter-p source) source (resource:value source))))
    (unless (emitter-p value) (error "~S is not a particle emitter" source))
    (emitter-options value)))

(defun particles-form (source)
  "The editable settings for an emitter or resource name, ready for RESOURCE:DATA-TEXT."
  (copy-list (particle-source source)))

(defun particle-rgb (from to u)
  (loop for shift in '(0 8 16) for bits = (byte 8 shift)
        sum (ash (round (+ (* (- 1 u) (ldb bits from)) (* u (ldb bits to)))) shift)))

(defun map-particles (visit source seconds)
  "At SECONDS from start, call VISIT for each live particle with X Y VX VY SIZE RGB ALPHA.
Coordinates are local pixels, velocities pixels per second, alpha 0 through 255.
Return the count. Sampling order and frame rate do not affect the result."
  (check-type seconds (real 0))
  (destructuring-bind (&key preset seed rate life size width speed angle spread wind gravity start end)
      (particle-source source)
    (let* ((radians (/ pi 180)) (count 0) (now (float seconds 1d0)))
      (loop for id from (max 0 (floor (* (- now life) rate))) to (floor (* now rate))
            for age = (- now (/ (float id 1d0) rate))
            for state = (ldb (byte 32 0) (+ (* id 2654435761) (* (1+ seed) 2246822519)))
            when (<= 0 age life) do
              (flet ((sample ()
                       (setf state (ldb (byte 32 0) (+ 1013904223 (* 1664525 state))))
                       (/ state 4294967296d0)))
                (let* ((duration (* life (+ .7d0 (* .3d0 (sample))))) (u (/ age duration)))
                  (when (< u 1)
                    (let* ((theta (* radians (+ angle (* spread (- (sample) .5d0)))))
                           (speed (* speed (+ .7d0 (* .55d0 (sample)))))
                           (vx (+ wind (* speed (sin theta)))) (vy (* (- speed) (cos theta)))
                           (x (+ (* width (- (sample) .5d0)) (* vx age)))
                           (y (* age (+ vy (* .5d0 gravity age))))
                           (radius (* size (+ .55d0 (* .6d0 (sample)))
                                      (case preset (:smoke (+ .6d0 (* u 2))) (:fire (- 1 (* .91d0 u))) (t 1))))
                           (alpha (* (case preset (:smoke 65) (:rain 190) (t 255))
                                     (min 1 (* 5 (- 1 u))) (if (eq preset :smoke) (min 1 (* 6 u)) 1))))
                      (incf count)
                      (funcall visit x y vx (+ vy (* gravity age)) radius (particle-rgb start end u) (round alpha)))))))
      count)))

(defun particles (source x y seconds &optional (scale 1))
  "Paint SOURCE, an emitter or registered resource name, at X,Y and return the live count.
Supply elapsed SECONDS, or seek to any nonnegative time. SCALE affects distance and size."
  (let ((preset (getf (particle-source source) :preset)))
    (map-particles
     (lambda (dx dy vx vy size rgb alpha)
       (let ((u (+ x (* scale dx))) (v (+ y (* scale dy))) (r (* scale size)))
         (flet ((puff (radius opacity)
                  (p:rect (surface) (- u radius) (- v radius) (* 2 radius) (* 2 radius) rgb radius nil (* opacity (fade alpha))))
                (trail (time width opacity)
                  (line u v (- u (* scale time vx)) (- v (* scale time vy)) rgb (* alpha opacity) (* r width))))
           (ecase preset
             (:rain (trail .045 1/2 1))
             (:sparks (trail .055 1 .22) (trail .022 .7 1) (puff (* r .65) 1))
             (:fire (puff (* 1.9 r) .07) (puff r .7))
             (:smoke (puff (* 1.5 r) .2) (puff (* 1.25 r) .4) (puff r .5))))))
     source seconds)))

(resource:register-kind :particles :types '("particles") :read 'read-particles)
