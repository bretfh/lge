(require :asdf)
(asdf:load-system :lisp-graphics/app-sdl)
(asdf:load-system :lisp-graphics/app-browser)
(unless (find-package :courtyard) (load "examples/courtyard/application.lisp"))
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

(defun now () (lisp-graphics/run/trace:now))

(defun static-sdl (factory width height)
  "Measure from each queued invalidation to GL submission, excluding swap and readback."
  (let ((start (now)) (times nil) (used 0) pixels bytes first-upload first-time live)
    (app:run factory :backend :sdl :width width :height height :frames 33 :clock (constantly 0)
      :capture
      (lambda (host)
        (let* ((driver (lisp-graphics/app/runtime:driver host))
               (device (sdl::driver-device driver))
               (upload (lisp-graphics/sdl/graph:device-uploaded device))
               (objects (hash-table-count (lisp-graphics/sdl/graph:device-resources device))))
          (if (zerop (app:sample host))
              (setf first-time (- (now) start) first-upload upload live objects
                    pixels (sdl:read-pixels host))
              (progn
                (push (- (now) start) times)
                (incf used (- (sb-ext:get-bytes-consed) bytes))
                (assert (and (zerop upload) (= live objects)))))
          (app:post host (lambda () (setf bytes (sb-ext:get-bytes-consed) start (now)))))))
    (setf times (sort times #'<))
    (format t "~&Parity SDL first ~D us, ~D upload bytes, ~D live. 32 redraws p50 ~D us, p95 ~D us, ~D bytes allocated/frame, zero upload~%"
            first-time first-upload live (nth 15 times) (nth 30 times) (round used 32))
    pixels))

(defun scene-bytes (id)
  "Exclude only the connection probe. An idle browser still measures round-trip time."
  (loop for (kind bytes) in (lisp-graphics/serve/meter:kinds-of id)
        unless (equal kind "pong") sum bytes))

(defun static-browser (host)
  "Force eight unchanged redraws after a real client joins. Count actual outgoing traffic."
  (let* ((id (first (lisp-graphics/serve/socket:ids)))
         (initial (lisp-graphics/serve/meter:bytes-of id))
         (before (scene-bytes id))
         (ready (sb-thread:make-semaphore))
         (remaining 8))
    (labels ((redraw ()
               (if (zerop remaining)
                   (sb-thread:signal-semaphore ready)
                   (progn (decf remaining) (app:post host #'redraw)))))
      (app:post host #'redraw)
      (assert (sb-thread:wait-on-semaphore ready :timeout 5)))
    (let ((delta (- (scene-bytes id) before)))
      (assert (member id (lisp-graphics/serve/socket:ids) :test #'equal))
      (format t "~&Parity browser ~D initial socket bytes, ~D scene and ~D probe bytes over eight static redraws~%"
              initial delta (- (lisp-graphics/serve/meter:bytes-of id) initial delta))
      (assert (zerop delta) () "Unexpected traffic ~S" (lisp-graphics/serve/meter:kinds-of id)))))

(defun compare-factory (factory)
  (let* ((port (+ 21000 (random 500))) (w 1280) (h 800) (native (static-sdl factory w h)))
    (let ((browser (app:run factory :backend :browser :width w :height h
                            :clock (constantly 0) :port port)))
      (unwind-protect
           (progn
             (assert (page:open-page (format nil "http://127.0.0.1:~D/" port) (1+ port)))
             (compare-images native (screenshot w h) w h)
             (static-browser browser))
        (unwind-protect (page:close-page) (app:stop browser))))))
(compare-factory #'courtyard:make-courtyard)
(format t "~&PASS Courtyard SDL and browser framebuffer comparison~%")

(defun record-samples (backend factory)
  "Record the same four simulation steps before translation, including initial declarations."
  (let* ((time 0) (count 5) (frames (make-array count :initial-element nil))
         (ready (sb-thread:make-semaphore))
         (host (app:run factory :backend backend :width 640 :height 360
                        :frames count :port (+ 22000 (random 500)) :seed 42 :rate 30
                        :clock (lambda () (incf time 34/1000))
                        :observe (lambda (frame)
                                   (let ((n (getf frame :sample)))
                                     (when (<= n count) (setf (aref frames (1- n)) frame))
                                     (when (= n count) (sb-thread:signal-semaphore ready)))))))
    (unwind-protect
         (progn
           (when (eq backend :headless)
             (loop repeat (1- count) do (app:drive host :seconds 34/1000)))
           (assert (sb-thread:wait-on-semaphore ready :timeout 10))
           (loop for frame across frames for tick from 0 do
             (assert (= tick (getf frame :tick)) ()
                     "~A expected tick ~D, saw ~D" backend tick (getf frame :tick)))
           frames)
      (app:stop host))))

(defun compare-samples (name backend expected actual)
  "Keep the original decoded entries for the debugger. Identify the first differing row."
  (loop for a across expected for b across actual do
    (dolist (key '(:sample :seed :tick :elapsed :dropped-time :resources :output :events))
      (let ((x (getf a key)) (y (getf b key)))
        (unless (equalp x y)
          (let* ((i (and (listp x) (listp y) (mismatch x y :test #'equalp)))
                 (*print-length* 8) (*print-level* 5))
            (error "~A on ~A, tick ~D, shared ~A~@[ row ~D~]. Expected ~S, received ~S"
                   name backend (getf a :tick) key i (if i (nth i x) x) (if i (nth i y) y))))))))

(dolist (name '("bounce" "flock" "stage" "arcade" "orrery"))
  (asdf:load-system (format nil "~A/application" name))
  (let* ((symbol (string-upcase name)) (class (find-symbol symbol symbol)))
    (flet ((factory () (make-instance class)))
      (let ((reference (record-samples :headless #'factory)))
        (assert (getf (aref reference 0) :output))
        (dolist (backend '(:sdl :browser))
          (compare-samples name backend reference (record-samples backend #'factory)))
        (format t "~&PASS ~A on all three hosts, resources, draws and cues through tick 4~%" name)))))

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
