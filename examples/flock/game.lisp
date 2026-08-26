(defpackage #:flock
  (:use #:cl)
  (:local-nicknames (#:d #:lge2/data)
                    (#:actors #:lge2/run/actors)
                    (#:program #:lge2/gl/program)
                    (#:scene #:lge2/wire/scene)
                    (#:s #:lge2/shared/scalar)
                    (#:sock #:lge2/serve/socket)
                    (#:boids #:flock/boids)
                    (#:shader #:lge2/gl/shader))
  (:documentation "Boids, and no client code.

Three rules over a uniform grid: keep apart, point the way your neighbours
point, move towards where they are. Everything the browser needs arrives as a
frame, and the renderer is the engine's, unmodified.

Turn the knobs while it runs and the flock changes shape under you:

  (flock:knob :separation 40.0)   they spread out
  (flock:knob :cohesion 2.5)      they ball up
  (flock:knob :perception 12.0)   they stop being a flock at all
  (flock:spill 3000)              more of them
  (flock:reshade)                 after editing a shader mixin

State is parallel arrays and not a vector of structs, because that is the shape
the component store wants and this is what it will be measured against.")
  (:export #:start #:stop #:spill #:knob #:knobs #:reshade #:count-of
           #:screen #:tinted #:boid #:*width* #:*height*))
(in-package #:flock)

(defparameter *width* 1280)
(defparameter *height* 720)
(defparameter *rate* 60)
(defparameter *send-every* 2
  "Ticks between frames on the wire. Seven floats a boid is 37 bytes of base64,
so three thousand of them at sixty a second is six megabytes a second and the
socket, not the tick, is what falls over first.")
(defparameter *clear* #(0.03 0.04 0.06))

(defparameter *perception* 36.0)
(defparameter *separation* 15.0)
(defparameter *max-speed* 140.0)
(defparameter *min-speed* 60.0)
(defparameter *max-force* 260.0)
(defparameter *sep-weight* 1.7)
(defparameter *ali-weight* 1.0)
(defparameter *coh-weight* 0.9)
(defparameter *margin* 90.0)
(defparameter *turn* 220.0)
(defparameter *size* 7.0)

(defvar *count* 0)
(defvar *cap* 0)
(defvar *x* (make-array 0 :element-type 'single-float))
(defvar *y* (make-array 0 :element-type 'single-float))
(defvar *vx* (make-array 0 :element-type 'single-float))
(defvar *vy* (make-array 0 :element-type 'single-float))
(defvar *cols* 0)
(defvar *rows* 0)
(defvar *cell* 1.0)
(defvar *counts* (make-array 0 :element-type '(unsigned-byte 32)))
(defvar *starts* (make-array 0 :element-type '(unsigned-byte 32)))
(defvar *cursor* (make-array 0 :element-type '(unsigned-byte 32)))
(defvar *items* (make-array 0 :element-type '(unsigned-byte 32)))
(defvar *clock* 0.0)
(defvar *tick* 0)
(defvar *pending* (d:box '()))

(defparameter *knobs*
  '((:perception . *perception*) (:separation . *separation*)
    (:max-speed . *max-speed*) (:min-speed . *min-speed*)
    (:sep-weight . *sep-weight*) (:ali-weight . *ali-weight*)
    (:coh-weight . *coh-weight*) (:size . *size*))
  "Every number worth turning while it runs, by the name you turn it under.
Written down so KNOBS can print them and KNOB can refuse one that is not here.")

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
                         :uniforms (list "u_resolution" "u_time")
                         :attributes (list "a_pos" "a_color")))

(defun count-of () *count*)

(defun knobs ()
  (mapcar (lambda (pair) (list (car pair) (symbol-value (cdr pair)))) *knobs*))

(defun knob (name value)
  "Set one of *KNOBS* while it runs."
  (let ((place (cdr (assoc name *knobs*))))
    (unless place
      (error "no knob called ~s; there is ~{~s~^ ~}" name (mapcar #'car *knobs*)))
    (setf (symbol-value place) (float value 1.0))))

(defun %grow (n)
  (setf *cap* n
        *x* (make-array n :element-type 'single-float :initial-element 0.0)
        *y* (make-array n :element-type 'single-float :initial-element 0.0)
        *vx* (make-array n :element-type 'single-float :initial-element 0.0)
        *vy* (make-array n :element-type 'single-float :initial-element 0.0)
        *items* (make-array n :element-type '(unsigned-byte 32)
                              :initial-element 0)))

(defun %grid ()
  "Bins the width of one perception radius, so a neighbour is in this cell or
one of the eight touching it and never further."
  (setf *cell* (max 8.0 *perception*)
        *cols* (max 1 (1+ (floor *width* *cell*)))
        *rows* (max 1 (1+ (floor *height* *cell*))))
  (let ((n (* *cols* *rows*)))
    (unless (= n (length *counts*))
      (setf *counts* (make-array n :element-type '(unsigned-byte 32))
            *starts* (make-array n :element-type '(unsigned-byte 32))
            *cursor* (make-array n :element-type '(unsigned-byte 32))))))

(defun spill (n)
  "Make the flock N boids. Call it while it runs."
  (setf boids:*width* (float *width* 1.0)
        boids:*height* (float *height* 1.0))
  (boids:build n)
  (setf *count* n))

(defun %cell-of (i)
  (let ((cx (min (1- *cols*) (max 0 (floor (aref *x* i) *cell*))))
        (cy (min (1- *rows*) (max 0 (floor (aref *y* i) *cell*)))))
    (+ (* cy *cols*) cx)))

(defun %bin ()
  "Every boid into its cell, as counts, starts and a packed item list.

Three passes and no consing: count, prefix sum, place. A list per cell would be
the obvious thing and would hand the collector one cons per boid per tick."
  (%grid)
  (fill *counts* 0)
  (dotimes (i *count*)
    (incf (aref *counts* (%cell-of i))))
  (let ((at 0))
    (dotimes (c (length *counts*))
      (setf (aref *starts* c) at
            (aref *cursor* c) at)
      (incf at (aref *counts* c))))
  (dotimes (i *count*)
    (let ((c (%cell-of i)))
      (setf (aref *items* (aref *cursor* c)) i)
      (incf (aref *cursor* c)))))

(defmacro do-neighbours ((j i) &body body)
  "Every boid J in the nine cells around boid I."
  (let ((cx (gensym)) (cy (gensym)) (gx (gensym)) (gy (gensym))
        (c (gensym)) (k (gensym)))
    `(let ((,cx (min (1- *cols*) (max 0 (floor (aref *x* ,i) *cell*))))
           (,cy (min (1- *rows*) (max 0 (floor (aref *y* ,i) *cell*)))))
       (loop :for ,gy :from (max 0 (1- ,cy)) :to (min (1- *rows*) (1+ ,cy))
             :do (loop :for ,gx :from (max 0 (1- ,cx)) :to (min (1- *cols*) (1+ ,cx))
                       :do (let ((,c (+ (* ,gy *cols*) ,gx)))
                             (loop :for ,k :from (aref *starts* ,c)
                                     :below (+ (aref *starts* ,c) (aref *counts* ,c))
                                   :do (let ((,j (aref *items* ,k)))
                                         (unless (= ,j ,i) ,@body)))))))))

(defun %clamp-force (fx fy)
  (let ((m (sqrt (+ (* fx fx) (* fy fy)))))
    (if (> m *max-force*)
        (values (* fx (/ *max-force* m)) (* fy (/ *max-force* m)))
        (values fx fy))))

(defun %steer (i seconds)
  (let ((sx 0.0) (sy 0.0) (ax 0.0) (ay 0.0) (cx 0.0) (cy 0.0)
        (near 0) (seen 0)
        (px (aref *x* i)) (py (aref *y* i))
        (r2 (* *perception* *perception*))
        (s2 (* *separation* *separation*)))
    (do-neighbours (j i)
      (let* ((dx (- px (aref *x* j)))
             (dy (- py (aref *y* j)))
             (d2 (+ (* dx dx) (* dy dy))))
        (when (< d2 r2)
          (incf seen)
          (incf ax (aref *vx* j))
          (incf ay (aref *vy* j))
          (incf cx (aref *x* j))
          (incf cy (aref *y* j))
          (when (and (< d2 s2) (> d2 0.0001))
            (incf near)
            (incf sx (/ dx d2))
            (incf sy (/ dy d2))))))
    (let ((fx 0.0) (fy 0.0))
      (when (plusp near)
        (incf fx (* *sep-weight* sx 900.0))
        (incf fy (* *sep-weight* sy 900.0)))
      (when (plusp seen)
        (incf fx (* *ali-weight* (- (/ ax seen) (aref *vx* i))))
        (incf fy (* *ali-weight* (- (/ ay seen) (aref *vy* i))))
        (incf fx (* *coh-weight* (- (/ cx seen) px)))
        (incf fy (* *coh-weight* (- (/ cy seen) py))))
      (when (< px *margin*) (incf fx *turn*))
      (when (> px (- *width* *margin*)) (decf fx *turn*))
      (when (< py *margin*) (incf fy *turn*))
      (when (> py (- *height* *margin*)) (decf fy *turn*))
      (multiple-value-bind (fx fy) (%clamp-force fx fy)
        (incf (aref *vx* i) (float (* fx seconds) 1.0))
        (incf (aref *vy* i) (float (* fy seconds) 1.0))))))

(defun %move (i seconds)
  (let* ((vx (aref *vx* i))
         (vy (aref *vy* i))
         (speed (sqrt (+ (* vx vx) (* vy vy)))))
    (when (> speed 0.0001)
      (let ((want (s:clamp speed *min-speed* *max-speed*)))
        (setf vx (* vx (/ want speed))
              vy (* vy (/ want speed)))))
    (setf (aref *vx* i) (float vx 1.0)
          (aref *vy* i) (float vy 1.0)
          (aref *x* i) (float (s:clamp (+ (aref *x* i) (* vx seconds))
                                       0.0 (float *width* 1.0)) 1.0)
          (aref *y* i) (float (s:clamp (+ (aref *y* i) (* vy seconds))
                                       0.0 (float *height* 1.0)) 1.0))))

(defun %hue (angle)
  "Three cosines a third of a turn apart. Colour follows heading, so a flock
turning together reads as one thing rather than as a thousand."
  (let ((third (/ s:+tau+ 3.0)))
    (values (+ 0.45 (* 0.45 (s:cos* angle)))
            (+ 0.45 (* 0.45 (s:cos* (- angle third))))
            (+ 0.50 (* 0.40 (s:cos* (+ angle third)))))))

(defun packed ()
  "Four sixteen-bit numbers a boid: x, y, angle, size.

Position is quantised against the world's own size rather than sent as a float.
A boid is seven pixels across in a world twelve hundred wide, so sixteen bits is
a fiftieth of a pixel and nobody can see the difference; it is a little over
half the bytes of a float, every frame, forever."
  (let ((out (make-array (* 4 *count*) :element-type '(unsigned-byte 16)))
        (sx (/ 65535.0 (float *width* 1.0)))
        (sy (/ 65535.0 (float *height* 1.0))))
    (declare (type (simple-array (unsigned-byte 16) (*)) out)
             (type single-float sx sy)
             (optimize (speed 3) (safety 1)))
    (lge2/ecs/iterate:with-columns ((px boids:position x) (py boids:position y)
                                    (vx boids:velocity dx) (vy boids:velocity dy))
      (dotimes (i *count* out)
        (let ((at (* i 4))
              (angle (s:atan2* (aref vy i) (aref vx i))))
          (setf (aref out at)
                (min 65535 (max 0 (round (* (aref px i) sx))))
                (aref out (+ at 1))
                (min 65535 (max 0 (round (* (aref py i) sy))))
                (aref out (+ at 2))
                (logand (round (* (+ angle s:+pi+) scene:+angle-scale+)) #xffff)
                (aref out (+ at 3))
                (min 65535 (max 0 (round *size*)))))))))

(defun tints ()
  "One packed colour a boid, as 0xRRGGBB. Three bytes where three floats were."
  (let ((out (make-array *count* :element-type '(unsigned-byte 32))))
    (lge2/ecs/iterate:with-columns ((vx boids:velocity dx) (vy boids:velocity dy))
      (dotimes (i *count* out)
        (let ((angle (s:atan2* (aref vy i) (aref vx i))))
          (multiple-value-bind (r g b) (%hue angle)
            (setf (aref out i)
                  (logior (ash (min 255 (max 0 (round (* 255.0 r)))) 16)
                          (ash (min 255 (max 0 (round (* 255.0 g)))) 8)
                          (min 255 (max 0 (round (* 255.0 b))))))))))))

(defun scene-frame ()
  (scene:scene :packed (packed) :tint (tints) :count *count* :time *clock*))

(defun config-frame ()
  (scene:config :width *width* :height *height*
                :clear *clear* :program "boid" :shape "dart"))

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

(defun tick (seconds)
  (let ((seconds (min seconds 0.05)))
    (dolist (act (%take-pending)) (%apply act))
    (incf *clock* seconds)
    (incf *tick*)
    (boids:tick seconds)
    (when (zerop (mod *tick* *send-every*))
      (sock:broadcast (scene-frame)))))

(defun reshade ()
  (declare-program)
  (sock:broadcast (program:frame)))

(defun watch-shaders ()
  "Resend whenever a shader class moves.

Redefining TINTED at the REPL re-derives BOID, which lands here, which puts the
new program on the wire. Nothing is rebuilt and nobody reloads.

Under a name of its own, so this and whatever else is listening both run. The
game used to own the only slot there was."
  (shader:watch :flock
                (lambda (name)
                  (when (member name (list 'boid 'screen 'tinted))
                    (reshade)))))

(defun greet (id)
  (sock:send-to id (program:frame))
  (sock:send-to id (config-frame))
  (sock:send-to id (scene-frame)))

(defun start (&key (port 8080) (count 1200))
  (declare-program)
  (spill count)
  (setf *clock* 0.0 *tick* 0)
  (actors:boot)
  (sock:on "act"
           (lambda (id act)
             (declare (ignore id))
             (when (scene:act-down act)
               (d:swap! *pending*
                        (lambda (all) (cons (list (scene:act-name act)) all))))))
  (setf sock:*on-join* #'greet)
  (sock:start :port port)
  (watch-shaders)
  (actors:repeat (/ 1.0 *rate*) #'tick :as :flock :what "the flock tick")
  (format t "~&; flock: http://localhost:~a  -- ~d boids, click for more~%"
          port count)
  t)

(defun stop ()
  (actors:cancel :flock)
  (shader:unwatch :flock)
  (sock:stop)
  (actors:leave)
  t)
