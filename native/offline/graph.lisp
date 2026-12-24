(load "native/graph.lisp")
(load "src/shared/math.lisp")
(load "src/gl/sample.lisp")
(in-package #:lisp-graphics/offline)
(export '(*scene* make-clip sample-pose graph-command))
(defvar *scene* nil)

(defun graph-command (op pass mesh)
  (ecase op
    (14 (cl-user::reset-graph pass))
    (15 (cl-user::register-draw pass mesh))
    (16 (cl-user::render-plan))))

(defun floats (items)
  (make-array (length items) :element-type 'single-float :initial-contents items))

(defun make-channel (channel)
  (when channel
    (destructuring-bind (times data width) channel
      (lisp-graphics/gl/sample:channel (floats times) (floats data) width))))

(defun make-clip (description)
  (destructuring-bind (duration parents binds tracks) description
    (list duration parents (floats binds)
          (mapcar (lambda (track) (mapcar #'make-channel track)) tracks))))

(defvar *trs* (make-array 10 :element-type 'single-float))
(defvar *local* (make-array 16 :element-type 'single-float))
(defun sample-track (track now out)
  (lisp-graphics/gl/sample:vec3 (first track) now out 0 0.0)
  (lisp-graphics/gl/sample:quat (second track) now out 3)
  (lisp-graphics/gl/sample:vec3 (third track) now out 7 1.0))

(defun sample-pose (clip time out base &optional correct)
  ;; Accumulate parent transforms before applying any inverse bind.
  (destructuring-bind (duration parents binds tracks) clip
    (let ((now (mod (float time 1.0) duration)))
      (loop for track in tracks for parent in parents for at from base by 16 for joint from 0
            do (sample-track track now *trs*)
               (when correct (funcall correct joint *trs*))
               (lisp-graphics/gl/sample:compose *trs* *local* 0)
               (if (minusp parent)
                   (lisp-graphics/gl/sample:copy16 *local* 0 out at)
                   (lisp-graphics/gl/sample:mul16 out (+ base (* parent 16)) *local* 0 out at)))
      (loop for i from 0 below (length binds) by 16
            do (lisp-graphics/gl/sample:mul16 out (+ base i) binds i *local* 0)
               (lisp-graphics/gl/sample:copy16 *local* 0 out (+ base i)))))
  out)

(export '(install-graph hud-rows button-at))
(defun button-at (page x y)
  (dolist (button (nth page (getf *scene* :menus)))
    (destructuring-bind (tag left top right bottom) button
      (when (and (<= left x) (< x right) (<= top y) (< y bottom))
        (return tag)))))

(defvar *hud* nil)
(defun hud-rows (&rest values)
  "Update the exported numeric slots. The last digit of a decimal is tenths."
  (unless *hud* (setf *hud* (copy-seq (asset "lge/hud"))))
  (let ((digits (asset "lge/digits")) (fields (getf *scene* :hud)))
    (assert (= (length fields) (length values)))
    (loop for (base width stride bank decimals) in fields for value in values
          do (let ((column 0)
                   (n (mod (round (* value (if (= decimals 1) 10 1)))
                           (expt 10 (- width decimals)))))
               (fill *hud* 0 :start base :end (+ base (* stride width)))
               (labels ((put-digit (digit)
                          (let ((from (+ bank (* stride (+ (* width digit) column)))))
                            (replace *hud* digits :start1 (+ base (* column stride))
                                     :start2 from :end2 (+ from stride)))
                          (incf column))
                        (whole (i)
                          (when (>= i 10) (whole (floor i 10)))
                          (put-digit (mod i 10))))
                 (if (= decimals 1)
                     (progn (whole (floor n 10)) (put-digit 10) (put-digit (mod n 10)))
                     (whole n))))))
  *hud*)

#+lge-offline-audio
(progn
  (export '(play silence))
  (defvar *events* (make-array 129 :element-type '(unsigned-byte 32) :initial-element 0))
  (defun queue-sound (bank source)
    (let ((i (aref *events* 0)))
      (when (< i 64)
        (setf (aref *events* (+ 1 (* 2 i))) bank
              (aref *events* (+ 2 (* 2 i))) source
              (aref *events* 0) (1+ i)))))
  (defun play (name source)
    "Queue a one-shot for a numeric source. The audio host drains once per frame."
    (check-type source (integer 0 4294967295))
    (let ((bank (position name (getf *scene* :sounds) :test #'equal)))
      (unless bank (error "Unknown sound ~S" name))
      (queue-sound bank source)))
  (defun silence ()
    (setf (aref *events* 0) 0)
    (queue-sound #xffffffff 0))
  (defvar *silent* (make-array 1 :element-type '(unsigned-byte 32) :initial-element 0))
  (defun drain ()
    (let ((count (aref *events* 0)))
      (if (zerop count) *silent*
        (prog1 (subseq *events* 0 (1+ (* 2 count)))
          (setf (aref *events* 0) 0))))))

(defun install-graph (&key reset advance input page matrices streams)
  "Bind a graph descriptor to its callbacks. Stream order matches :streams."
  (assert (= (length streams) (length (getf *scene* :streams))))
  (install :reset (lambda (initial seed)
                    #+lge-offline-audio (setf (aref *events* 0) 0)
                    (funcall reset initial seed))
           :advance advance :input input :count (or page (constantly 0))
           :graph (lambda (op n x y)
                    (declare (ignore y))
                    (case op
                      (10 (funcall matrices))
                      (11 (funcall (nth n streams)))
                      #+lge-offline-audio (17 (drain))
                      (otherwise (graph-command op n x))))))
