(require :asdf)
(asdf:load-system :lisp-graphics/app-sdl)
(asdf:load-system :lisp-graphics/app-browser)
(load "examples/courtyard/application.lisp")
(load "test/live-harness.lisp")

(defpackage #:lisp-graphics/test/app-parity
  (:use #:cl)
  (:local-nicknames (#:app #:lisp-graphics/app) (#:page #:lisp-graphics/test/live-harness)
                    (#:sdl #:lisp-graphics/app-sdl) (#:scene #:lisp-graphics/scene)
                    (#:display #:lisp-graphics/scene/display)))
(in-package #:lisp-graphics/test/app-parity)

(defun screenshot (width height)
  (let ((params (make-hash-table :test 'equal)))
    (setf (gethash "width" params) width (gethash "height" params) height
          (gethash "deviceScaleFactor" params) 1 (gethash "mobile" params) nil)
    (page::ask "Emulation.setDeviceMetricsOverride" params))
  (loop repeat 20
        for result = (gethash "result" (page::ask "Page.captureScreenshot"))
        do (multiple-value-bind (bytes w h)
               (lisp-graphics/gl/png:png-octets-of (page::unbase64 (gethash "data" result)))
             (when (and (= w width) (= h height)
                        (loop for i below (length bytes) by 16 thereis (> (aref bytes i) 100)))
               (return bytes)))
           (sleep .05)
        finally (error "No visible browser image at the requested size")))

(defun compare-images (native web w h)
  "Ignore alpha. Flip GL's row origin before measuring RGB outliers."
  (let ((outliers 0) (total 0))
    (dotimes (y h)
      (dotimes (x w)
        (let ((worst 0)
              (a (* 4 (+ x (* w (- h 1 y)))))
              (b (* 4 (+ x (* w y)))))
          (dotimes (c 3)
            (let ((difference (abs (- (aref native (+ c a)) (aref web (+ c b))))))
              (incf total difference)
              (setf worst (max worst difference))))
          (when (> worst 12) (incf outliers)))))
    (format t "~&Parity ~Dx~D, ~D pixels outside 12 RGB units, mean error ~,3F~%"
            w h outliers (/ total (* w h 3)))
    (assert (< outliers (* .01 w h)))
    (assert (< total (* w h 3)))))

(defun compare-factory (factory)
  (let ((port (+ 21000 (random 500))) (w 1280) (h 800) (native nil))
    (app:run factory :backend :sdl :width w :height h :frames 1
             :capture (lambda (host) (setf native (sdl:read-pixels host))))
    (let ((browser (app:run factory :backend :browser :width w :height h :port port)))
      (unwind-protect
           (progn
             (assert (page:open-page (format nil "http://127.0.0.1:~D/" port) (1+ port)))
             (compare-images native (screenshot w h) w h))
        (unwind-protect (page:close-page) (app:stop browser))))))
(compare-factory #'courtyard:make-courtyard)
(format t "~&PASS Courtyard SDL and browser framebuffer comparison~%")

(defun first-sample (backend factory)
  "Compare application output before the adapter translates it or a live clock advances."
  (let* ((sample nil)
         (host (app:run factory :backend backend :width 640 :height 360
                        :frames 1 :port (+ 22000 (random 500)) :seed 42 :clock (constantly 0)
                        :observe (lambda (frame) (unless sample (setf sample frame))))))
    (unwind-protect (getf sample :output)
      (app:stop host))))

(dolist (name '("bounce" "flock" "stage" "arcade" "orrery"))
  (asdf:load-system (format nil "~A/application" name))
  (let* ((symbol (string-upcase name)) (class (find-symbol symbol symbol)))
    (flet ((factory () (make-instance class)))
      (let ((reference (first-sample :headless #'factory)))
        (assert reference)
        (dolist (backend '(:sdl :browser))
          (assert (equalp reference (first-sample backend #'factory))
                  () "~A initial sample differs on ~A" name backend))
        (format t "~&PASS ~A headless, SDL and browser initial scene data~%" name)))))

(when (uiop:getenv "LGE_RIG")
  (let* ((kind (scene:load-rig (uiop:getenv "LGE_RIG")))
         (props (scene:object "phase" .5 "keys" #(#(0 0 .5 30 0 0))))
         (actor (scene:object "id" "actor" "name" "Actor" "type" kind "props" props))
         (level (scene:object "id" "main" "name" "Main" "nodes" (vector actor)))
         (doc (scene:object "version" 1 "entry" "main" "name" "Rig" "scenes" (vector level)))
         (factory (scene:project-factory doc :playing nil)))
    (flet ((review ()
             (let ((root (funcall factory)))
               (setf (display:camera root) #(0 0 6 .55 .63)
                     (display:selection root) "actor"
                     (display:review root) #(-1 0 0))
               root)))
      (compare-factory #'review)
      (format t "~&PASS posed GLB with selected joint on both hosts~%"))))
