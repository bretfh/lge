(require :asdf)
(asdf:load-system "lisp-graphics/core")
(asdf:load-system "lisp-graphics/world")

(defpackage #:portable-gate
  (:use #:cl)
  (:local-nicknames (#:core #:lisp-graphics/core)
                    (#:world #:lisp-graphics/world)))
(in-package #:portable-gate)

(defclass courtyard (core:scene)
  ((level :reader level :initarg :level)))

(defun make-courtyard ()
  (let ((file (asdf:system-relative-pathname
               "lisp-graphics" "examples/courtyard/project.json")))
    (make-instance 'courtyard
                   :level (world:make-world (world:load-project file)))))

(defmethod core:handle-event ((self courtyard) (event (eql :open)))
  (let ((level (level self)))
    (world:interact level :target (world:find-actor level "west")))
  (core:invalidate self)
  t)

(defmethod core:advance ((self courtyard) seconds)
  (world:advance (level self) :seconds seconds)
  (core:invalidate self))

(defmethod core:next-wakeup ((self courtyard)) 1/60)

(let* ((root (make-courtyard)) (level (level root)))
  (core:mount root (make-instance 'core:headless))
  (unwind-protect
       (progn
         (core:drive root :events '(:open))
         (loop repeat 60 do (core:drive root :seconds 1/60))
         (flet ((state (id key)
                  (world:state-value (world:find-actor level id) key)))
           (assert (= 1 (state "west" "amount")))
           (assert (zerop (state "east" "amount")))
           (state "lamps" "count")))
    (core:unmount root)))
