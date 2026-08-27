(require :asdf)
(asdf:load-system :flock)

(defpackage #:lge2/test/bench
  (:use #:cl))
(in-package #:lge2/test/bench)

(defvar *game* (make-instance 'flock:flock :check-client nil)
  "One game to tick. The bench measures the tick, and the tick is a method now,
so it needs something to dispatch on.")

(defparameter +counts+ '(300 1200 3000 6000 12000 25000))
(defparameter +ticks+ 60)
(defparameter +step+ (/ 1.0 60))

(defun ms (thunk times)
  "Milliseconds per call, averaged over TIMES."
  (let ((start (get-internal-real-time)))
    (dotimes (i times) (funcall thunk))
    (/ (* 1000.0 (- (get-internal-real-time) start))
       internal-time-units-per-second times)))

(defun bench-tick (n)
  (flock:spill n)
  (dotimes (i 5) (lge2/game/protocol:tick *game* +step+))
  (ms (lambda () (lge2/game/protocol:tick *game* +step+)) +ticks+))

(defun bench-ecs (n)
  (flock/boids:build n)
  (dotimes (i 5) (flock/boids:tick +step+))
  (ms (lambda () (flock/boids:tick +step+)) +ticks+))

(defun consed-by (thunk times)
  (sb-ext:gc :full t)
  (let ((before (sb-ext:get-bytes-consed)))
    (dotimes (i times) (funcall thunk))
    (- (sb-ext:get-bytes-consed) before)))

(defun bench-wire (n)
  (flock:spill n)
  (ms (lambda () (com.inuoe.jzon:stringify (flock::scene-frame))) 20))

(defun main ()
  (flock::declare-program)
  (format t "~&~%  boids    structs ms   components ms   faster   ceiling Hz~%")
  (format t "  ---------------------------------------------------------~%")
  (dolist (n +counts+)
    (let* ((old (bench-tick n))
           (new (bench-ecs n)))
      (format t "  ~6d  ~11,2f  ~14,2f  ~6,1fx  ~11,1f~%"
              n old new (if (plusp new) (/ old new) 0.0)
              (if (plusp new) (/ 1000.0 new) 0.0))))
  (format t "~%  allocation over 60 component ticks at 12000: ~a bytes~%"
          (progn (flock/boids:build 12000)
                 (consed-by (lambda () (flock/boids:tick +step+)) 60)))
  (format t "~%  tick is the simulation alone, serial, one thread.~%")
  (format t "  wire is building and stringifying one scene frame.~%")
  (format t "  ceiling is what the tick alone would allow, ignoring everything else.~%~%"))

(main)
(sb-ext:exit :code 0)
