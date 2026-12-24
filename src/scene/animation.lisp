(defpackage #:lisp-graphics/scene/animation
  (:use #:cl #:lisp-graphics/scene/document #:lisp-graphics/scene/play)
  (:local-nicknames (#:sample #:lisp-graphics/gl/sample))
  (:export #:clip-time #:move-time #:blend-joint #:corrections #:correct-joint #:emit-placement))
(in-package #:lisp-graphics/scene/animation)

(defun clip-time (actor world duration)
  "Return the playback time in seconds. A held pose preserves phase one."
  (let ((start (* duration (property actor "phase"))) (rate (property actor "rate")))
    (if (or (zerop (world-clock world)) (zerop rate)) start
        (mod (+ start (* (world-clock world) rate)) duration))))

(defun move-time (actor duration)
  "Sample the movement clip in seconds using distance travelled and playback rate."
  (mod (* (state actor "moveTime") (property actor "rate")) duration))

(defun blend-joint (idle at moving offset weight)
  "Blend two local joint transforms in place before applying parent transforms.
AT and OFFSET are the starts of the ten-float translation, rotation and scale rows."
  (dolist (i '(0 1 2 7 8 9))
    (setf (aref idle (+ at i))
          (+ (* (- 1.0 weight) (aref idle (+ at i)))
             (* weight (aref moving (+ offset i))))))
  (sample:slerp (aref idle (+ at 3)) (aref idle (+ at 4))
                (aref idle (+ at 5)) (aref idle (+ at 6))
                (aref moving (+ offset 3)) (aref moving (+ offset 4))
                (aref moving (+ offset 5)) (aref moving (+ offset 6))
                weight idle (+ at 3)))

(defun corrections (actor &optional (index (property actor "clip")))
  "Group the specified clip's local rotation keys by joint index."
  (let ((tracks (make-hash-table)))
    (loop for row across (property actor "keys")
          when (= (aref row 0) index) do (push row (gethash (aref row 1) tracks)))
    tracks))

(defun correct-joint (pose at rows phase)
  "Apply interpolated local rotation keys to a sampled TRS row starting at AT.
Missing endpoints contribute zero rotation. ROWS may be in any order."
  (when rows
    (let ((a #(0 0 0 0 0 0)) (b #(0 0 1 0 0 0)))
      (dolist (row rows)
        (when (<= (aref a 2) (aref row 2) phase) (setf a row))
        (when (<= phase (aref row 2) (aref b 2)) (setf b row)))
      (let* ((start (aref a 2)) (span (- (aref b 2) start))
             (mix (if (zerop span) 0 (/ (- phase start) span))))
        (flet ((component (i)
                 (float (* (/ pi 180) (+ (* (- 1 mix) (aref a i))
                                         (* mix (aref b i)))) 1.0)))
          (multiple-value-bind (x y z w)
              (sample:from-scaled-angle-axis (component 3) (component 4) (component 5))
            (multiple-value-bind (i j k r)
                (sample:q* (aref pose (+ at 3)) (aref pose (+ at 4))
                           (aref pose (+ at 5)) (aref pose (+ at 6)) x y z w)
              (setf (aref pose (+ at 3)) i (aref pose (+ at 4)) j
                    (aref pose (+ at 5)) k (aref pose (+ at 6)) r))))))))

(defun emit-placement (actor emit)
  "Send an animated instance's world transform, scale and RGB tint to EMIT."
  (let ((colour (property actor "colour")))
    (multiple-value-bind (x y z yaw) (position-of actor)
      (funcall emit x y z yaw (property actor "scale")
               (lisp-graphics/scene/geometry::channel colour 1)
               (lisp-graphics/scene/geometry::channel colour 3)
               (lisp-graphics/scene/geometry::channel colour 5)))))
