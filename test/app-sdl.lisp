(require :asdf)
(asdf:load-system :lisp-graphics/app-sdl)
(load "examples/courtyard/application.lisp")
(assert (not (find-package :lisp-graphics/serve/socket)))
(assert (not (find-package :lisp-graphics/build/jscl)))
(let ((first nil) (count 0) (now 0))
  (lisp-graphics/app:run #'courtyard:make-courtyard :backend :sdl :width 320 :height 200 :frames 3
    :clock (lambda () (incf now 1/60))
    :capture
    (lambda (host)
      (incf count)
      (multiple-value-bind (bytes w h) (lisp-graphics/app-sdl:read-pixels host)
        (assert (= (* 4 w h) (length bytes)))
        (assert (loop for i below (length bytes) by 4 thereis (/= (aref bytes i) (aref bytes 0))))
        (unless first
          (setf first bytes)
          (lisp-graphics/sdl:push-event
           (lisp-graphics/app-sdl::driver-window (lisp-graphics/app/runtime:driver host))
           '(:key 44 0)))
        (when (= count 3)
          (assert (= 1/30 (lisp-graphics/app:elapsed host)))
          (let* ((world (courtyard:level (lisp-graphics/app:root host)))
                 (gate (lisp-graphics/world:find-actor world "west")))
            (assert (plusp (lisp-graphics/world:state-value gate "amount")))
            (assert (not (equalp bytes first))))))))
  (assert (= count 3)))
(format t "~&PASS SDL offscreen graph, input and readback~%")

(let (working source rejected recovered)
  (handler-bind ((warning (lambda (condition)
                            (when (search "Keeping the last linked program" (princ-to-string condition))
                              (setf rejected t) (muffle-warning condition)))))
    (lisp-graphics/app:run #'courtyard:make-courtyard :backend :sdl :width 320 :height 200 :frames 3
      :capture
      (lambda (host)
        (let ((pixels (lisp-graphics/app-sdl:read-pixels host)))
          (case (lisp-graphics/app:sample host)
            (0 (setf working pixels source (lisp-graphics/gl/program:named "blocks"))
               (lisp-graphics/render:program "blocks" :vertex "invalid" :fragment "invalid"))
            (1 (assert (and rejected (equalp working pixels)))
               (lisp-graphics/render:program "blocks"
                 :vertex (lisp-graphics/gl/program:vertex-body source)
                 :fragment "out vec4 frag; void main(){frag=vec4(1.,0.,0.,1.);}"))
            (2 (setf recovered (not (equalp working pixels)))))))))
  (assert recovered))
(format t "~&PASS SDL invalid shader rollback and subsequent valid edit~%")

(load "test/app-controls.lisp")
(let* ((host (lisp-graphics/app:run #'lisp-graphics/test/app-controls:make-counter
               :backend :sdl :width 320 :height 200 :frames 2
               :capture (lambda (host)
                          (when (zerop (lisp-graphics/app:sample host))
                            (dolist (e '((:down 85 25) (:up 85 25) (:key 43 0) (:key-up 43 0)
                                         (:key 40 0) (:key-up 40 0)))
                              (lisp-graphics/sdl:push-event (lisp-graphics/ui/runtime:app-window host) e))))))
       (root (lisp-graphics/app:root host)))
  (assert (= 2 (lisp-graphics/test/app-controls:total root)))
  (assert (eq :original (first (lisp-graphics/test/app-controls:result root)))))
(format t "~&PASS portable SDL counter, tab and commit through the window queue~%")

(let ((first nil) (budget nil) (count 0))
  (lisp-graphics/app:run #'courtyard:make-courtyard :backend :sdl :width 320 :height 200
    :frames 24 :clock (constantly 0) :rate 60
    :capture
    (lambda (host)
      (let* ((driver (lisp-graphics/app/runtime:driver host))
             (device (lisp-graphics/app-sdl::driver-device driver))
             (uploads (lisp-graphics/sdl/graph:device-uploaded device))
             (live (hash-table-count (lisp-graphics/sdl/graph:device-resources device)))
             (bytes (lisp-graphics/app-sdl:read-pixels host)))
        (incf count)
        (unless first (setf first bytes budget live))
        (assert (and (equalp first bytes) (= live budget) (plusp live)))
        (assert (if (member count '(1 9 17)) (plusp uploads) (zerop uploads)))
        (when (member count '(8 16))
          (lisp-graphics/app:post host (lambda () (lisp-graphics/app-sdl::recreate-context driver))))
        (lisp-graphics/core:invalidate (lisp-graphics/app:root host)))))
  (assert (= count 24))
  (format t "~&PASS ~D stable graph resources, no redundant uploads across 21 redraws and two context replacements~%" budget))
