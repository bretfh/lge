(in-package #:lisp-graphics/studio/app)

(defun stop-clip ()
  (when *preview-clip*
    (setf *preview-clip* nil *preview-rate* nil)
    (install (edit-world))))

(defun toggle-clip ()
  (if *preview-clip*
      (stop-clip)
      (progn
        (unless (pose:active-p) (error "Choose Pose joints first"))
        (install (edit-world))
        (setf *preview-clip* t))))

(defun tempo ()
  (or *preview-rate* (property (actor-at) "rate")))

(defun set-tempo (request)
  (unless (pose:active-p) (error "Choose Pose joints first"))
  (let ((rate (num (field request "value"))))
    (unless (<= 0 rate 8) (error "Tempo must be between 0 and 8"))
    (setf *preview-rate* nil)
    (cond ((equal (field request "op") "preview-tempo")
           (setf *preview-rate* rate *refresh* :pose))
          ((/= rate (property (actor-at) "rate"))
           (let ((phase (property (actor-at) "phase")))
             (lisp-graphics/studio/workspace:command (object "op" "property" "key" "rate" "value" rate))
             (when *preview-clip*
               (setf (gethash "phase" (actor-properties (actor-at))) phase)))))))

(defun advance-clip (dt)
  (let* ((a (actor-at)) (i (property a "clip"))
         (duration (aref (field (figure-info) "durations") i)))
    (when (and (plusp duration) (plusp (tempo)))
      (setf (gethash "phase" (actor-properties a))
            (mod (+ (property a "phase") (/ (* dt (tempo)) duration)) 1))
      (unless (s:dirty *game*) (setf (s:dirty *game*) :pose)))))
