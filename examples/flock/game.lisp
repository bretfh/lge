(in-package #:flock)

(defvar *pending* (d:box '()))

(knob:defknob :perception *perception*)
(knob:defknob :separation *separation*)
(knob:defknob :max-speed *max-speed*)
(knob:defknob :min-speed *min-speed*)
(knob:defknob :sep-weight *sep-weight*)
(knob:defknob :ali-weight *ali-weight*)
(knob:defknob :coh-weight *coh-weight*)
(knob:defknob :size *size*)

(shader:define-shader-entity screen () ())

(shader:define-class-shader (screen :vertex)
  "layout(location = 0) in vec2 a_pos;"
  "layout(location = 1) in vec3 a_color;"
  "uniform vec2 u_resolution;"
  "out vec3 v_color;"
  "void main() {"
  "  vec2 clip = (a_pos / u_resolution) * 2.0 - 1.0;"
  "  gl_Position = vec4(clip.x, -clip.y, 0.0, 1.0);"
  "  v_color = a_color;"
  "}")

(shader:define-shader-entity tinted () ())

(shader:define-class-shader (tinted :fragment 10)
  "vec3 tint(vec3 c) { return c; }")

(shader:define-shader-entity boid (screen tinted) ())

(shader:define-class-shader (boid :fragment 100)
  "in vec3 v_color;"
  "out vec4 frag;"
  "void main() { frag = vec4(tint(v_color), 0.92); }")

(defun declare-program ()
  (shader:entity-program 'boid
                         :uniforms (list "u_resolution")
                         :attributes (list "a_pos" "a_color")))

(defun spill (n)
  "Make the flock N boids. Call it while it runs."
  (setf boids:*width* (float *width* 1.0)
        boids:*height* (float *height* 1.0))
  (boids:build n)
  (setf *count* n))

(defun tints ()
  "One packed colour a boid, as 0xRRGGBB. Three bytes where three floats were."
  (let ((out (make-array *count* :element-type '(unsigned-byte 32))))
    (lisp-graphics/ecs/iterate:with-columns ((vx boids:velocity dx) (vy boids:velocity dy))
      (dotimes (i *count* out)
        (let ((angle (s:atan2* (aref vy i) (aref vx i))))
          (multiple-value-bind (r g b) (%hue angle)
            (setf (aref out i)
                  (logior (ash (min 255 (max 0 (round (* 255.0 r)))) 16)
                          (ash (min 255 (max 0 (round (* 255.0 g)))) 8)
                          (min 255 (max 0 (round (* 255.0 b))))))))))))

(defun %take-pending ()
  (let ((taken '()))
    (d:swap! *pending* (lambda (all) (setf taken all) '()))
    (reverse taken)))

(defun %apply (act)
  (let ((name (first act)))
    (cond ((string= name "Space") (spill *count*))
          ((string= name "KeyR") (spill *count*))
          ((string= name "pointer")
           (let ((n (min 8000 (round (* 1.5 (max 8 *count*))))))
             (spill n)))
          (t nil))))

(defclass flock (game:game)
  ((count :initarg :count :reader how-many :initform 1200))
  (:default-initargs :name "flock" :rate 60)
  (:documentation "A flock of boids. COUNT is how many it starts with; SPILL
changes it while it runs."))

(defmethod game:setup ((g flock))
  (declare-program)
  (setf *clock* 0.0 *tick* 0)
  (spill (how-many g)))

(defun reshade ()
  "Re-declare the program, for when the GLSL source strings themselves moved.

A shader CLASS edit needs nothing: it re-derives every class under it and
re-declares the program by itself. This is for *VERTEX* and *FRAGMENT*, which are
strings the program is built from and not part of any class."
  (declare-program))

(defmethod game:tick ((g flock) seconds)
  (dolist (act (%take-pending)) (%apply act))
  (let ((dt (min seconds .05)))
    (incf *clock* dt)
    (incf *tick*)
    (boids:tick dt)))

(defmethod core:enter ((g flock) (host app:context))
  (app:bind-action host :space :key :space)
  (app:bind-action host :reset :key :r))

(defmethod core:handle-event ((g flock) event)
  (cond ((eq event :space) (%apply '("Space")))
        ((eq event :reset) (%apply '("KeyR")))
        ((and (consp event) (eq :down (car event))) (%apply (cons "pointer" (cdr event))))
        (t (return-from core:handle-event (call-next-method))))
  (core:invalidate g))

(defmethod core:render ((g flock) (host app:context))
  (render:sprites host "flock" (packed) (tints) :width *width* :height *height*
                  :clear *clear* :shape :dart :fragment (program:fragment-body (program:named "boid"))))

(defmethod lisp-graphics/app/runtime:initial-bindings ((root flock))
  (list (cons '*pending* (d:box nil)) (cons '*clock* 0.0) (cons '*tick* 0)
        (cons 'boids::*cols* 0) (cons 'boids::*rows* 0) (cons 'boids::*cell* 36.0)
        (cons 'boids::*counts* (copy-seq boids::*counts*))
        (cons 'boids::*starts* (copy-seq boids::*starts*))
        (cons 'boids::*cursor* (copy-seq boids::*cursor*))
        (cons 'boids::*items* (copy-seq boids::*items*))))

(defun start ()
  (app:run (lambda () (make-instance 'flock)) :backend :sdl :title "Flock"))
