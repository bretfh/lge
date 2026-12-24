(defpackage #:lisp-graphics/client/carry
  (:use #:cl #:jscl/ffi)
  (:import-from #:lisp-graphics/client/js #:aget #:alen)
  (:import-from #:lisp-graphics/client/keys #:held-p)
  (:import-from #:lisp-graphics/client/input #:buttons)
  (:import-from #:lisp-graphics/client/view #:settled-yaw)
  (:import-from #:lisp-graphics/shared/scalar #:sin* #:cos*)
  (:import-from #:lisp-graphics/wire/carry #:carry-live #:carry-x #:carry-y #:carry-z
                #:carry-heading #:carry-body #:carry-run #:carry-back #:carry-turn #:carry-follows
                #:carry-aloft #:carry-vy #:carry-floor #:carry-jump #:carry-gravity
                #:carry-keys #:carry-places)
  (:export #:live-p #:eye #:yaw #:rows #:predict))
(in-package #:lisp-graphics/client/carry)

(defvar *carry* nil)
(defvar *at* 0.0)
(defvar *places* (new #j:Object))
(defvar *samples* '())
(defvar *launch* (list 0.0 0.0))
(defvar *px* nil)
(defvar *pz* nil)
(defvar *iyaw* 0.0)
(defvar *iup* 0.0)
(defvar *arc* nil)
(defvar *jump-held* nil)
(defvar *eye-off* nil)
(defvar *settling* nil)
(defvar *steering* nil)
(defvar *predicted-at* nil)
(defvar *eye-out* (new #j:Float32Array 3))

(defun %seconds () (/ ((oget #j:performance "now")) 1000.0))

(defun %accept (parsed)
  (let ((places (new #j:Object))
        (keys (carry-keys parsed))
        (flat (carry-places parsed)))
    (when (and keys flat)
      (dotimes (i (alen keys))
        (let ((key (aget keys i))
              (j (* 4 i)))
          (setf (oget places key)
                (cons (list (aget flat j) (aget flat (+ j 1)) (aget flat (+ j 2)) (aget flat (+ j 3)))
                      (let ((had (oget places key)))
                        (if (consp had) had '())))))))
    (setf *carry* parsed *at* (%seconds) *places* places)
    (unless lisp-graphics/client/view:*eye-from* (setf lisp-graphics/client/view:*eye-from* #'eye))
    (unless lisp-graphics/client/view:*yaw-from* (setf lisp-graphics/client/view:*yaw-from* #'yaw))
    (unless lisp-graphics/client/blend:*rows-from* (setf lisp-graphics/client/blend:*rows-from* #'rows))))

(lisp-graphics/client/net:on "carry" #'%accept)

(defun live-p ()
  (and *carry* (carry-live *carry*) (< (- (%seconds) *at*) 0.5)))

(defun %held (action) (if (held-p action) 1 0))

(defun %latency ()
  (let ((rtt (oget (oget #j:window "lge2stats") "rttMedian")))
    (if (numberp rtt) (max 0.0 (min 0.15 (/ rtt 1000.0))) 0.0)))

(defun %sample (now)
  (let* ((b (logand (buttons) 3))
         (steering (logtest b 2))
         (forward (max -1 (min 1 (- (if (= b 3) 1 (%held "forward")) (%held "back")))))
         (side (max -1 (min 1 (+ (- (%held "strafe-right") (%held "strafe-left"))
                                 (if steering (- (%held "right") (%held "left")) 0)))))
         (moving (or (/= forward 0) (/= side 0)))
         (aloft (carry-aloft *carry*))
         (turn (if steering
                   0.0
                   (* (carry-turn *carry*) (if (or moving aloft) 0.75 1.0) (- (%held "left") (%held "right")))))
         (yaw (if steering (or (settled-yaw) (carry-heading *carry*)) (+ (carry-heading *carry*) *iyaw*)))
         (n (max 1.0 (sqrt (+ (* forward forward) (* side side)))))
         (speed (if (minusp forward) (carry-back *carry*) (carry-run *carry*)))
         (vx (/ (* speed (+ (* (- forward) (sin* yaw)) (* side (cos* yaw)))) n))
         (vz (/ (* speed (- (* (- forward) (cos* yaw)) (* side (sin* yaw)))) n)))
    (if aloft
        (setf vx (first *launch*) vz (second *launch*))
        (setf *launch* (list vx vz)))
    (setf *steering* steering
          *samples* (cons (list now vx vz turn) *samples*))))

(defun %arc-y (arc now)
  (destructuring-bind (t0 y0 v0 seen) arc
    (declare (ignore seen))
    (let ((since (- now t0)))
      (- (+ y0 (* v0 since)) (* 0.5 (carry-gravity *carry*) since since)))))

(defun %served-at () (- *at* (* 0.5 (%latency))))

(defun %anchor ()
  (list (%served-at) (carry-y *carry*) (carry-vy *carry*) t))

(defun %track-arc (now)
  (let ((pressed (and (held-p "jump") (not *jump-held*))))
    (setf *jump-held* (held-p "jump"))
    (cond ((carry-aloft *carry*)
           (cond ((or (null *arc*)
                      (> (abs (- (%arc-y *arc* (%served-at)) (carry-y *carry*))) 0.5))
                  (setf *arc* (%anchor)))
                 (t (setf (fourth *arc*) t))))
          ((and *arc* (or (fourth *arc*) (> (- now (first *arc*)) 0.4)))
           (setf *arc* nil *settling* now))
          ((and pressed (null *arc*))
           (setf *arc* (list now (carry-y *carry*) (carry-jump *carry*) nil))))))

(defun %rise (now)
  (cond ((not (plusp (carry-gravity *carry*))) (setf *arc* nil) 0.0)
        (t (%track-arc now)
           (if *arc*
               (- (max (%arc-y *arc* now) (carry-floor *carry*)) (carry-y *carry*))
               0.0))))

(defun %carry (x z dt)
  (let* ((v (first *samples*))
         (mx (if *px* (+ *px* (* dt (second v))) x))
         (mz (if *pz* (+ *pz* (* dt (third v))) z))
         (pull (if (or (<= dt 0.0) (> (+ (abs (- x mx)) (abs (- z mz))) 3.0)) 1.0 (min 1.0 (/ dt 0.1)))))
    (setf *px* (+ mx (* (- x mx) pull))
          *pz* (+ mz (* (- z mz) pull)))))

(defun predict ()
  (let ((now (%seconds))
        (clock lisp-graphics/client/view:*clock*))
    (unless (eql *predicted-at* clock)
      (cond ((live-p)
             (%sample now)
             (let ((from (- *at* (%latency))) (ix 0.0) (iz 0.0) (iyaw 0.0))
               (loop :for (s older) :on *samples*
                     :while older
                     :do (let ((dt (- (first s) (max from (first older)))))
                           (when (plusp dt)
                             (incf ix (* dt (second s)))
                             (incf iz (* dt (third s)))
                             (incf iyaw (* dt (fourth s))))))
               (%carry (+ (carry-x *carry*) ix) (+ (carry-z *carry*) iz)
                       (if *predicted-at* (min 0.1 (- clock *predicted-at*)) 0.0))
               (setf *iyaw* iyaw
                     *iup* (%rise now))
               (loop :for tail :on *samples*
                     :when (and (second tail) (< (first (second tail)) (- now 1.0)))
                       :do (setf (cdr tail) nil) (return))))
            (t (setf *samples* '() *px* nil *pz* nil *iyaw* 0.0 *iup* 0.0 *arc* nil *settling* nil)))
      (setf *predicted-at* clock))))

(defun %face-offset ()
  (if *steering*
      (let ((settled (settled-yaw))) (if settled (- settled (carry-heading *carry*)) 0.0))
      *iyaw*))

(defun rows (key out)
  (predict)
  (let ((places (and (live-p) (oget *places* key)))
        (any nil))
    (when (consp places)
      (dolist (place places any)
        (destructuring-bind (slot stride at flags) place
          (let ((base (+ (* slot stride) at)))
            (when (and (>= slot 0) (< (+ base 3) (alen out)))
              (setf any t)
              (when (logtest flags 1)
                (setf (oget out base) *px* (oget out (+ base 2)) *pz*))
              (when (logtest flags 2)
                (setf (oget out (+ base 1)) (+ (carry-y *carry*) *iup*)))
              (when (logtest flags 4)
                (setf (oget out (+ base 3)) (+ (carry-body *carry*) (%face-offset)))))))))))

(defun %eye-y (served)
  (let ((off (- served (carry-y *carry*))))
    (when (and *settling*
               (or (null *eye-off*)
                   (< (abs (- off *eye-off*)) 0.05)
                   (> (- (%seconds) *settling*) 0.6)))
      (setf *settling* nil))
    (cond ((or *arc* *settling*) (+ (carry-y *carry*) *iup* (or *eye-off* off)))
          (t (setf *eye-off* off) served))))

(defun eye (yaw mixed)
  (declare (ignore yaw))
  (predict)
  (cond ((live-p)
         (setf (oget *eye-out* 0) *px*
               (oget *eye-out* 1) (%eye-y (aget mixed 1))
               (oget *eye-out* 2) *pz*)
         *eye-out*)
        (t mixed)))

(defun yaw (yaw)
  (predict)
  (if (and (live-p) (carry-follows *carry*) (not *steering*)) (+ yaw *iyaw*) yaw))
