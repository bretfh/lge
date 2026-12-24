(defpackage #:flock
  (:use #:cl)
  #-miser
  (:local-nicknames (#:d #:lisp-graphics/data)
                    (#:knob #:lisp-graphics/game/knob)
                    (#:program #:lisp-graphics/gl/program)
                    (#:scene #:lisp-graphics/wire/scene)
                    (#:s #:lisp-graphics/shared/scalar)
                    (#:app #:lisp-graphics/app)
                    (#:core #:lisp-graphics/core)
                    (#:render #:lisp-graphics/render)
                    (#:boids #:flock/boids)
                    (#:frame #:lisp-graphics/wire/frame)
                    (#:shader #:lisp-graphics/gl/shader)
                    (#:game #:lisp-graphics/game/protocol))
  (:documentation "Boids, and no client code.

Three rules over a uniform grid: keep apart, point the way your neighbours
point, move towards where they are. Everything the browser needs arrives as a
frame, and the renderer is the engine's, unmodified.

Turn the knobs while it runs and the flock changes shape under you:

  (flock:knob :separation 40.0)   they spread out
  (flock:knob :cohesion 2.5)      they ball up
  (flock:knob :perception 12.0)   they stop being a flock at all
  (flock:spill 3000)              more of them

Editing a shader mixin needs no verb at all: redefining one re-derives every
class under it, which re-declares the program, which the engine resends. RESHADE
is here for editing the source strings the program is built from, which is a
different thing and not a class change.

State is parallel arrays and not a vector of structs, because that is the shape
the component store wants and this is what it will be measured against.")
  (:export #:flock #:spill #:reshade #:count-of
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

(defun count-of () *count*)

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
      (let ((want (lisp-graphics/shared/scalar:clamp speed *min-speed* *max-speed*)))
        (setf vx (* vx (/ want speed))
              vy (* vy (/ want speed)))))
    (setf (aref *vx* i) (float vx 1.0)
          (aref *vy* i) (float vy 1.0)
          (aref *x* i) (float (lisp-graphics/shared/scalar:clamp (+ (aref *x* i) (* vx seconds))
                                       0.0 (float *width* 1.0)) 1.0)
          (aref *y* i) (float (lisp-graphics/shared/scalar:clamp (+ (aref *y* i) (* vy seconds))
                                       0.0 (float *height* 1.0)) 1.0))))

(defun %hue (angle)
  "Three cosines a third of a turn apart. Colour follows heading, so a flock
turning together reads as one thing rather than as a thousand."
  (let ((third (/ lisp-graphics/shared/scalar:+tau+ 3.0)))
    (values (+ 0.45 (* 0.45 (lisp-graphics/shared/scalar:cos* angle)))
            (+ 0.45 (* 0.45 (lisp-graphics/shared/scalar:cos* (- angle third))))
            (+ 0.50 (* 0.40 (lisp-graphics/shared/scalar:cos* (+ angle third)))))))

(defmacro with-flock-columns (&body body)
  #+miser
  `(let ((px *x*) (py *y*) (vx *vx*) (vy *vy*)) ,@body)
  #-miser
  `(lisp-graphics/ecs/iterate:with-columns ((px boids:position x) (py boids:position y)
                                   (vx boids:velocity dx) (vy boids:velocity dy))
     ,@body))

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
    (with-flock-columns
      (dotimes (i *count* out)
        (let ((at (* i 4))
              (angle (lisp-graphics/shared/scalar:atan2* (aref vy i) (aref vx i))))
          (setf (aref out at)
                (min 65535 (max 0 (round (* (aref px i) sx))))
                (aref out (+ at 1))
                (min 65535 (max 0 (round (* (aref py i) sy))))
                (aref out (+ at 2))
                (logand (round (* (+ angle lisp-graphics/shared/scalar:+pi+) lisp-graphics/shared/scalar:+angle-scale+)) #xffff)
                (aref out (+ at 3))
                (min 65535 (max 0 (round *size*)))))))))
