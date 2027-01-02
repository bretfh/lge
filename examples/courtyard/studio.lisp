(defpackage #:courtyard/studio
  (:use #:cl)
  (:local-nicknames (#:studio #:lisp-graphics/studio) (#:ui #:lisp-graphics/ui)
                    (#:draft #:lisp-graphics/draft) (#:help #:lisp-graphics/help)
                    (#:doc #:lisp-graphics/studio/documents))
  (:export #:install #:gate-speed))
(in-package #:courtyard/studio)

(defun gate-speed (seconds)
  "Return the fraction a gate travels per second to open in SECONDS."
  (check-type seconds (real (0) *))
  (/ 1d0 seconds))

(defun set-duration (project scene node inputs)
  (flet ((by-id (id rows) (find id rows :test #'equal :key (lambda (row) (gethash "id" row)))))
    (let* ((level (by-id scene (gethash "scenes" project)))
           (gate (by-id node (gethash "nodes" level)))
           (props (gethash "props" gate))
           (change (make-hash-table :test 'equal)))
      (unless (equal "gate" (gethash "source" gate)) (error "Choose a courtyard gate."))
      (setf (gethash "label" change) "Set gate opening time"
            (gethash "old" change) (gethash "speed" props)
            (gethash "new" change) (gate-speed (gethash "seconds" inputs))
            (gethash "speed" props) (gethash "new" change))
      (values project change))))

(defclass timing (ui:component) ((project :initarg :project :reader project)))
(defmethod ui:view ((panel timing))
  (let* ((project (project panel)) (selection (studio:selection project))
         (rows (when (and selection (eq :scene-node (doc:reference-kind selection)))
                 (studio:properties project selection)))
         (rate (getf (find "speed" rows :test #'equal :key (lambda (row) (getf row :name))) :value))
         (text (if (and (realp rate) (plusp rate))
                   (format nil "At this speed, the gate opens in ~,2F s" (/ 1 rate))
                   "Select Gate A or Gate B.")))
    (ui:box (list (ui:label text :width :grow)) :id "gate-cycle" :width :grow :height 36)))

(defun install (project)
  "Add the gate timing panel, reversible duration edit and searchable example."
  (let ((catalog (help:make-catalog :courtyard/studio "courtyard/studio")))
    (help:add-task catalog "Calculate a gate speed" 'gate-speed :topics "timing duration"
                   :example "(courtyard/studio:gate-speed 1.25)" :effect "Returns 0.8 gate lengths per second.")
    (studio:register-help catalog))
  (studio:register-panel "Gate timing" (lambda () (make-instance 'timing :project project))
                         :dock :bottom :for '(:scene-node))
  (draft:register-operation "courtyard/set-duration" '(("seconds" :number))
                            "Set a courtyard gate's opening time in seconds." #'set-duration
                            :sample (let ((input (make-hash-table :test 'equal)))
                                      (setf (gethash "seconds" input) 1.25) input)))
