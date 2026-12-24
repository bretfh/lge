(defpackage #:bounce
  (:use #:cl)
  #-miser
  (:local-nicknames (#:d #:lisp-graphics/data)
                    (#:frame #:lisp-graphics/wire/frame)
                    (#:program #:lisp-graphics/gl/program)
                    (#:scene #:lisp-graphics/wire/scene)
                    (#:app #:lisp-graphics/app)
                    (#:core #:lisp-graphics/core)
                    (#:render #:lisp-graphics/render)
                    (#:game #:lisp-graphics/game))
  (:documentation "Bounce simulation shared between SBCL and the offline
Miser player. The SBCL game adapter owns shader declarations, socket queues
and the game protocol. Miser uses a seeded random stream for input replay.")
  (:export #:gravity #:spill #:bodies #:*gravity* #:*bounce* #:*width* #:*height*)
  #-miser (:export #:bounce #:reshade #:how-many #:*vertex* #:*fragment*))
(in-package #:bounce)

(defparameter *width* 960)
(defparameter *height* 540)
(defparameter *rate* 60 "Ticks a second.")
(defparameter +default-gravity+ 900.0)
(defparameter *gravity* +default-gravity+ "Pixels a second a second.")
(defparameter *bounce* 0.82 "How much of its speed a body keeps off a wall.")
(defparameter *drag* 0.999)
(defparameter *clear* #(0.05 0.05 0.08))

(defvar *bodies* (make-array 0 :adjustable t :fill-pointer t))
(defvar *clock* 0.0)

(defstruct (body (:constructor make-body (x y dx dy size spin r g b)))
  x y dx dy size spin (angle 0.0) r g b)

#+miser
(defvar *rng* (lisp-graphics/shared/rnd:make-rng 1))

(defun game-random (limit)
  "Give a local replay a seed while keeping the server's random state."
  #+miser (* limit (lisp-graphics/shared/rnd:rnd *rng*))
  #-miser (random limit))

(defun spawn (&optional x y)
  (vector-push-extend
   (make-body (or x (+ 40.0 (game-random (- *width* 80.0))))
              (or y (+ 40.0 (game-random (- *height* 80.0))))
              (- (game-random 400.0) 200.0)
              (- (game-random 300.0) 150.0)
              (+ 8.0 (game-random 26.0))
              (- (game-random 6.0) 3.0)
              (+ 0.35 (game-random 0.65))
              (+ 0.25 (game-random 0.55))
              (+ 0.40 (game-random 0.60)))
   *bodies*)
  (fill-pointer *bodies*))

(defun spill (n)
  "Make the world hold N bodies. Call it from the REPL while it runs."
  (setf (fill-pointer *bodies*) 0)
  (dotimes (i n (fill-pointer *bodies*)) (spawn)))

(defun gravity (pixels)
  (setf *gravity* (float pixels 1.0)))

(defun bodies () *bodies*)

(defun %step (b seconds)
  (setf (body-dy b) (+ (body-dy b) (* *gravity* seconds))
        (body-dx b) (* (body-dx b) *drag*)
        (body-x b) (+ (body-x b) (* (body-dx b) seconds))
        (body-y b) (+ (body-y b) (* (body-dy b) seconds))
        (body-angle b) (+ (body-angle b) (* (body-spin b) seconds)))
  (let ((half (* 0.5 (body-size b))))
    (when (< (body-x b) half)
      (setf (body-x b) half (body-dx b) (* (- (body-dx b)) *bounce*)))
    (when (> (body-x b) (- *width* half))
      (setf (body-x b) (- *width* half) (body-dx b) (* (- (body-dx b)) *bounce*)))
    (when (< (body-y b) half)
      (setf (body-y b) half (body-dy b) (* (- (body-dy b)) *bounce*)))
    (when (> (body-y b) (- *height* half))
      (setf (body-y b) (- *height* half)
            (body-dy b) (* (- (body-dy b)) *bounce*)))))

(defun packed ()
  "Four sixteen-bit numbers a body: x, y, angle, size, quantised against the
world's own size."
  (let ((out (make-array (* 4 (fill-pointer *bodies*))
                         :element-type '(unsigned-byte 16)))
        (sx (/ 65535.0 (float *width* 1.0)))
        (sy (/ 65535.0 (float *height* 1.0))))
    (loop :for i :below (fill-pointer *bodies*)
          :for b := (aref *bodies* i)
          :for at := (* i 4)
          :do (setf (aref out at)
                    (min 65535 (max 0 (round (* (body-x b) sx))))
                    (aref out (+ at 1))
                    (min 65535 (max 0 (round (* (body-y b) sy))))
                    (aref out (+ at 2))
                    (logand (round (* (+ (body-angle b) lisp-graphics/shared/scalar:+pi+)
                                      lisp-graphics/shared/scalar:+angle-scale+))
                            #xffff)
                    (aref out (+ at 3))
                    (min 65535 (max 0 (round (body-size b))))))
    out))

(defun tints ()
  "One packed colour a body, as 0xRRGGBB."
  (let ((out (make-array (fill-pointer *bodies*) :element-type '(unsigned-byte 32))))
    (loop :for i :below (fill-pointer *bodies*)
          :for b := (aref *bodies* i)
          :do (setf (aref out i)
                    (logior (ash (min 255 (max 0 (round (* 255.0 (body-r b))))) 16)
                            (ash (min 255 (max 0 (round (* 255.0 (body-g b))))) 8)
                            (min 255 (max 0 (round (* 255.0 (body-b b))))))))
    out))

(defun %apply (act)
  (let ((name (first act))
        (x (second act))
        (y (third act)))
    (cond ((string= name "Space") (setf *gravity* (if (zerop *gravity*) +default-gravity+ 0.0)))
          ((string= name "KeyR") (spill (fill-pointer *bodies*)))
          ((string= name "pointer") (spawn x y))
          (t nil))))

(defun advance (seconds)
  "Run the same simulation step in the server and the local player."
  (incf *clock* seconds)
  (dotimes (i (length *bodies*))
    (%step (aref *bodies* i) seconds)))
