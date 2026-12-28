(require :asdf)
(asdf:load-system :lisp-graphics/app-sdl)
(load "examples/courtyard/application.lisp")
(assert (not (find-package :lisp-graphics/serve/socket)))
(assert (not (find-package :lisp-graphics/build/jscl)))
(assert (not (find-package :lisp-graphics/network)))
(dolist (name '(:handshake :probe :scene :carry :mouse :repl :trace :page :touch))
  (assert (null (find-package (format nil "LISP-GRAPHICS/WIRE/~A" name)))))
(dolist (name '("GRAB" "LOOK"))
  (assert (not (fboundp (find-symbol name :lisp-graphics/wire/view)))))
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

#+miser
(defun check-gl-signature-reuse (device)
  (let ((lisp-graphics/sdl/graph::*device* device))
    (flet ((allocated (call)
             (assert (zerop (funcall call)))
             (let ((start (miser-ext:get-bytes-consed)))
               (dotimes (i 4096) (funcall call))
               (- (miser-ext:get-bytes-consed) start))))
      (let ((fixed (allocated (lambda () (lisp-graphics/sdl/graph::gl "GetError" :uint))))
            (dynamic (allocated (lambda () (cffi:foreign-funcall-pointer
                                            (lisp-graphics/sdl/graph::procedure "glGetError") () :uint)))))
        (assert (< fixed dynamic))
        (format t "~&PASS Miser GL signature reuse, ~D bytes vs ~D over 4096 calls~%" fixed dynamic)))))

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
        (unless first
          #+miser (check-gl-signature-reuse device)
          (setf first bytes budget live))
        (assert (and (equalp first bytes) (= live budget) (plusp live)))
        (assert (if (member count '(1 9 17)) (plusp uploads) (zerop uploads)))
        (when (member count '(8 16))
          (lisp-graphics/app:post host (lambda () (lisp-graphics/app-sdl::recreate-context driver))))
        (lisp-graphics/core:invalidate (lisp-graphics/app:root host)))))
  (assert (= count 24))
  (format t "~&PASS ~D stable graph resources, no redundant uploads across 21 redraws and two context replacements~%" budget))

(lisp-graphics/implementation:with-float-traps-masked (:invalid :divide-by-zero :overflow :underflow :inexact)
  (let ((window (lisp-graphics/sdl:open-window "Input" 160 100 :hidden t)))
    (unwind-protect
         (let ((events '((:pad-down 4 31) (:pad-up 4 31) (:finger-down (4 5) .25 .5 .75)
                         (:finger-move (4 5) .5 .5 .25) (:finger-up (4 5) .9 .6 0.0))))
           (dolist (event events) (lisp-graphics/sdl:push-event window event))
           (loop for wanted in events
                 for got = (loop repeat 100 for e = (lisp-graphics/sdl:next-event 5)
                                 when (eq (first wanted) (first e)) return e)
                 do (assert (equalp wanted got))))
      (lisp-graphics/sdl:close-window window))))
(format t "~&PASS gamepad and finger records round-trip through the SDL queue~%")

(defun lit-scene (sky)
  (let ((json (format nil "{\"version\":1,\"name\":\"Light\",\"entry\":\"main\",\"scenes\":[{\"id\":\"main\",\"name\":\"Light\",\"nodes\":[
{\"id\":\"root\",\"name\":\"Root\",\"type\":\"Group\",\"props\":{}},
{\"id\":\"floor\",\"name\":\"Floor\",\"type\":\"Floor\",\"parent\":\"root\",\"props\":{\"width\":8,\"depth\":8,\"colour\":\"#b0b0b0\"}},
~@[{\"id\":\"sky\",\"name\":\"Sky\",\"type\":\"Sky\",\"parent\":\"root\",\"props\":{\"colour\":\"~A\",\"fog\":0,\"ambient\":1}},
~]{\"id\":\"post\",\"name\":\"Post\",\"type\":\"Box\",\"parent\":\"root\",\"props\":{\"height\":3,\"colour\":\"#b0b0b0\"}}]}]}" sky)))
    (lisp-graphics/world:make-world (lisp-graphics/world:parse-project json))))
(defclass lit-view (lisp-graphics/core:scene) ((world :initarg :world :reader lit-world)))
(defmethod lisp-graphics/core:render ((self lit-view) (host lisp-graphics/app:context))
  (lisp-graphics/render:draw-world host (lit-world self)))
(defun lit-colors (sky &rest points)
  "The RGB sums drawn at each world point, and at the top left corner for :CORNER."
  (let ((world (lit-scene sky)) (out nil))
    (lisp-graphics/app:run (lambda () (make-instance 'lit-view :world world)) :backend :sdl :width 640 :height 400 :frames 1
      :capture
      (lambda (host)
        (multiple-value-bind (bytes w h) (lisp-graphics/app-sdl:read-pixels host)
          (multiple-value-bind (view projection)
              (lisp-graphics/scene/geometry:view-matrices (lisp-graphics/scene/presentation::fitted-camera world 640/400))
            (setf (aref projection 5) (* (aref projection 0) 640/400))
            (let ((matrix (lisp-graphics/shared/math:m4mul projection view)))
              (flet ((color (x y) (let ((at (* 4 (+ x (* w y))))) (loop for i below 3 collect (aref bytes (+ at i))))))
                (setf out (loop for point in points
                                collect (if (eq point :corner) (color 4 4)
                                            (flet ((row (k) (+ (aref matrix (+ k 12)) (loop for i below 3 sum (* (elt point i) (aref matrix (+ k (* 4 i))))))))
                                              (color (floor (* w (+ 1/2 (/ (row 0) 2)))) (floor (* h (- 1/2 (/ (row 1) 2)))))))))))))))
    out))
(destructuring-bind (lit shaded corner) (lit-colors nil '(-1.2 0 .93) '(1.2 0 -.93) :corner)
  (assert (< (reduce #'+ shaded) (* .8 (reduce #'+ lit))) () "No shadow beside the post: ~A lit, ~A shaded" lit shaded)
  (assert (every (lambda (a b) (<= (abs (- a b)) 1)) corner '(24 29 38)) () "A running scene shows the editing grid: ~A" corner)
  (destructuring-bind (sky) (lit-colors "#c04020" :corner)
    (assert (and (not (equal sky corner)) (> (max (first sky) (third sky)) (* 2 (second sky)))) () "The sky is ~A" sky)))
(format t "~&PASS a running scene has sunlight, shadows, its sky and no editing grid~%")
