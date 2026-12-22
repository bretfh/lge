;; Feed the Walk adapter a triangle sampling layer one of a two-layer atlas.
(defvar *test-mesh* nil)
(defvar *buttons* nil)
(defun walk-test-step (dt keys turn pitch &key init &allow-other-keys)
  (declare (ignore dt turn pitch))
  (setf *buttons* keys)
  (when init
    (walk-atlas (make-array 8 :element-type '(unsigned-byte 8)
                               :initial-contents '(0 0 0 255 255 20 10 255)) 1 2)
    (let ((vertices (make-array 27 :element-type 'single-float
                                :initial-contents
                                (mapcar #'float '(-1 -1 -2 0 0 0 1 0 1
                                                   1 -1 -2 1 0 0 1 0 1
                                                   0  1 -2 0 1 0 1 0 1)))))
      (setf *test-mesh* (walk-mesh vertices
                                   (make-array 3 :element-type '(unsigned-byte 32)
                                               :initial-contents '(0 1 2)) 9 8))
      (walk-update *test-mesh* vertices 3.0)))
  (walk-view 0.0 0.0 0.0 0.0 0.0 nil "Walk" "Material reload"))
(register-production :project *path* :walk #'walk-test-step :presentation "Materials")
(setf *refresh* t)
(capture (merge-pathnames "atlas.png" *studio-dir*))
(assert *test-mesh*)
(walk-shader "#version 300 es
precision highp float;
out vec4 color;
void main(){ color=vec4(0.,1.,0.,1.); }")
(capture (merge-pathnames "edit.png" *studio-dir*))
(assert (handler-case (progn (walk-shader "bad shader") nil) (error () t)))
(capture (merge-pathnames "retained.png" *studio-dir*))
(assert (equalp (alexandria:read-file-into-byte-vector (merge-pathnames "edit.png" *studio-dir*))
                (alexandria:read-file-into-byte-vector (merge-pathnames "retained.png" *studio-dir*))))
(assert (not (equalp (alexandria:read-file-into-byte-vector (merge-pathnames "edit.png" *studio-dir*))
                     (alexandria:read-file-into-byte-vector (merge-pathnames "atlas.png" *studio-dir*)))))
(format t "PASS Walk array texture, mesh update, live shader and rejected edit~%")
(assert (equal (a:bounds (a:target *editor* "viewport")) (list 0 0 (a:app-width *editor*) (a:app-height *editor*))))
(walk-overlay "Use" "Lantern" "" "" .1)
(event 3 41)
(assert (= *buttons* 128))
(capture (merge-pathnames "pause.png" *studio-dir*))
(event 4 41)
(event 3 41)
(assert (= *buttons* 0))
(event 3 9)
(assert (= *buttons* 64))
(frame)
(assert (= *buttons* 0))
(event 1 1 140 140)
(assert (= *buttons* 32))
(format t "PASS full viewport, HUD, pause and single-tick buttons~%")
