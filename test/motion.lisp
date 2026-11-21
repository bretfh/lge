(require :asdf)
(asdf:load-system :lge2)

(defpackage #:lge2/test/motion
  (:use #:cl)
  (:local-nicknames (#:skin #:lge2/gl/skin) (#:motion #:lge2/gl/motion)))
(in-package #:lge2/test/motion)

(defvar *checks* 0)
(defvar *failures* 0)

(defun fail (fmt &rest args)
  (incf *failures*)
  (format *error-output* "~&FAIL  ~?~%" fmt args))

(defmacro check (name form)
  `(progn (incf *checks*)
          (handler-case (unless ,form (fail "~a" ,name))
            (error (e) (fail "~a~%      ~a" ,name e)))))

(defun near (a b &optional (eps 1.0e-4)) (< (abs (- a b)) eps))

(defparameter +identity+ #(1 0 0 0  0 1 0 0  0 0 1 0  0 0 0 1))

(defun translation (x y z) (vector 1 0 0 0  0 1 0 0  0 0 1 0  x y z 1))

(skin:defskeleton "leg"
  :joints #("hip" "knee" "foot")
  :parents #(-1 0 1)
  :inverses (vector (translation 0 -2 0) (translation 0 -1 0) (translation 0 0 0)))

(defun bent (angle) (list (sin (* .5 angle)) 0.0 0.0 (cos (* .5 angle))))

(skin:defclip "stand"
  :skeleton "leg" :duration 1.0
  :joints (list (list 0 :translate (list (list 0.0 0.0 2.0 0.0)))
                (list 1 :translate (list (list 0.0 0.0 -1.0 0.0))
                        :rotate (list (cons 0.0 (bent -.3))))
                (list 2 :translate (list (list 0.0 0.0 -1.0 0.0)))))

(skin:defclip "kneel"
  :skeleton "leg" :duration 1.0
  :joints (list (list 0 :translate (list (list 0.0 0.0 1.5 0.0))
                        :rotate (list (cons 0.0 (bent .9))))
                (list 1 :translate (list (list 0.0 0.0 -1.0 0.0))
                        :rotate (list (cons 0.0 (bent -1.6))))
                (list 2 :translate (list (list 0.0 0.0 -1.0 0.0)))))

(skin:defclip "swing"
  :skeleton "leg" :duration 1.0 :loop t
  :joints (list (list 0 :translate (list (list 0.0 0.0 2.0 0.0))
                        :rotate (list (cons 0.0 (bent -.4)) (cons .5 (bent .4)) (cons 1.0 (bent -.4))))
                (list 1 :translate (list (list 0.0 0.0 -1.0 0.0)))
                (list 2 :translate (list (list 0.0 0.0 -1.0 0.0)))))

(defun leg () (skin:skeleton-named "leg"))

(defun pose-of (clip time)
  (motion:sample-pose (skin:clip-named clip) time (motion:pose-buffer (leg))))

(defun foot-of (pose) (multiple-value-list (motion:world-joint (leg) pose 2)))

(check "a sampled pose composes to the palette skin builds"
       (let ((ours (motion:pose-palette (leg) (pose-of "swing" .3) (skin:palette-buffer (skin:clip-named "swing"))))
             (theirs (skin:palette (skin:clip-named "swing") .3)))
         (every #'near ours theirs)))

(check "the world foot of the standing pose is under the hip"
       (destructuring-bind (x y z &rest q) (foot-of (pose-of "stand" 0.0))
         (declare (ignore q))
         (and (near x 0.0) (< y .1) (near z 0.0 .5))))

(let* ((in (motion:make-inertializer (leg) :halflife .1))
       (stand (pose-of "stand" 0.0))
       (kneel (pose-of "kneel" 0.0))
       (still (motion:velocity-buffer (leg))))
  (dotimes (i 5) (motion:inertialize in stand (/ 1.0 60)))
  (let ((before (copy-seq (motion:inertializer-pose in))))
    (motion:transition in kneel still)
    (let ((first (copy-seq (motion:inertialize in kneel (/ 1.0 60)))))
      (check "a transition starts where the previous pose was"
             (< (reduce #'max (map 'list (lambda (a b) (abs (- a b))) before first)) .05))
      (check "a transition does not start on the new pose"
             (> (abs (- (aref first 1) (aref kneel 1))) .3))
      (dotimes (i 120) (motion:inertialize in kneel (/ 1.0 60)))
      (check "two seconds later the new pose is reached"
             (every (lambda (a b) (near a b 1.0e-3)) (motion:inertializer-pose in) kneel)))))

(let* ((pose (pose-of "stand" 0.0)))
  (motion:two-bone (leg) pose 0 1 2 0.0 .4 .6 0.0 1.0 2.0)
  (check "two-bone puts the foot on a reachable target"
         (destructuring-bind (x y z &rest q) (foot-of pose)
           (declare (ignore q))
           (and (near x 0.0 1.0e-3) (near y .4 1.0e-3) (near z .6 1.0e-3))))
  (check "two-bone keeps the hip where it was"
         (destructuring-bind (x y z &rest q) (multiple-value-list (motion:world-joint (leg) pose 0))
           (declare (ignore q))
           (and (near x 0.0) (near y 2.0) (near z 0.0)))))

(let* ((pose (pose-of "stand" 0.0)))
  (motion:two-bone (leg) pose 0 1 2 0.0 -5.0 0.0 0.0 1.0 2.0)
  (check "two-bone stops short of an unreachable target, pointing at it"
         (destructuring-bind (x y z &rest q) (foot-of pose)
           (declare (ignore q))
           (and (near x 0.0 1.0e-3) (< y .02) (near z 0.0 1.0e-2)))))

(let ((lock (motion:make-foot-lock 0.0 0.0 0.0 :radius .5 :height 0.0))
      (dt (/ 1.0 60)))
  (motion:foot-lock-update lock 0.0 0.0 0.0 nil dt)
  (motion:foot-lock-update lock 0.0 0.0 0.0 t dt)
  (let ((held (loop for i from 1 to 30
                    collect (multiple-value-list (motion:foot-lock-update lock (* .005 i) 0.0 0.0 t dt)))))
    (check "a locked foot stays put while its input slides"
           (< (abs (first (car (last held)))) .01))
    (check "the lock is on" (motion:foot-lock-locked lock)))
  (dotimes (i 60) (motion:foot-lock-update lock .15 .3 0.0 nil dt))
  (check "released, the foot comes back to its input"
         (multiple-value-bind (x y) (motion:foot-lock-update lock .15 .3 0.0 nil dt)
           (and (near x .15 1.0e-3) (near y .3 1.0e-3))))
  (check "and the lock is off" (not (motion:foot-lock-locked lock))))

(let ((lock (motion:make-foot-lock 0.0 0.0 0.0 :radius .1)) (dt (/ 1.0 60)))
  (motion:foot-lock-update lock 0.0 0.0 0.0 t dt)
  (motion:foot-lock-update lock 0.0 0.0 0.0 t dt)
  (motion:foot-lock-update lock .5 0.0 0.0 t dt)
  (check "an input further than the radius unlocks the foot" (not (motion:foot-lock-locked lock))))

(format t "~&~d checks, ~d failures~%" *checks* *failures*)
(sb-ext:exit :code (if (plusp *failures*) 1 0))
