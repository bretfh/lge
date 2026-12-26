(defpackage #:lisp-graphics/scene/presentation
  (:use #:cl #:lisp-graphics/scene/document #:lisp-graphics/scene/play #:lisp-graphics/scene/display)
  (:local-nicknames (#:geo #:lisp-graphics/scene/geometry) (#:pic #:lisp-graphics/scene/picture) (#:sound #:lisp-graphics/scene/sound) (#:resource #:lisp-graphics/resource))
  (:export #:declared-sound)
  (:import-from #:lisp-graphics/scene/display #:declare-world))
(in-package #:lisp-graphics/scene/presentation)

(lisp-graphics/app/runtime:register-local '*rig* (lambda (backend symbol)
                                                  (declare (ignore backend)) (symbol-value symbol)))

(defun fitted-camera (world)
  "Frame the initial horizontal bounds, including transformed surface vertices."
  (let ((xmin nil) (xmax nil) (zmin nil) (zmax nil))
    (flet ((point (x z)
             (setf xmin (min x (or xmin x)) xmax (max x (or xmax x))
                   zmin (min z (or zmin z)) zmax (max z (or zmax z)))))
      (loop for box in (shapes world) for x = (aref box 1) for z = (aref box 3)
            for r = (/ (sqrt (+ (expt (aref box 4) 2) (expt (aref box 6) 2))) 2)
            do (point (- x r) (- z r)) (point (+ x r) (+ z r)))
      (dolist (actor (world-actors world))
        (multiple-value-bind (x y z) (position-of actor) (declare (ignore y)) (point x z))
        (when (actor-asset actor)
          (let ((v (mesh-points actor)))
            (loop for i below (length v) by 3 do (point (aref v i) (aref v (+ i 2))))))))
    (if xmin (vector (/ (+ xmin xmax) 2) (/ (+ zmin zmax) 2)
                     (max 6 (* 1.25 (sqrt (+ (expt (- xmax xmin) 2) (expt (- zmax zmin) 2))))) .55 .63)
        #(0 0 14 .55 .63))))

(defmethod lisp-graphics/render:draw-world ((host lisp-graphics/app:context) (world world)
                                          &key (camera :fit) selection (review #(-1 -1 0)) original
                                            (aspect (/ (lisp-graphics/app:width host) (lisp-graphics/app:height host))))
  (lisp-graphics/app/runtime:local host :world-geometry
    (lambda () (declare-world) t))
  (when (eq camera :fit)
    (let ((cameras (lisp-graphics/app/runtime:local
                    host :fit-cameras (lambda () (make-hash-table :weakness :key)))))
      (setf camera (or (gethash world cameras)
                       (setf (gethash world cameras) (fitted-camera world))))))
  (when camera
    (multiple-value-bind (view projection eye) (geo:view-matrices camera)
      (setf (aref projection 5) (* (aref projection 0) aspect))
      (lisp-graphics/render:camera host :projection projection :view view :eye eye)))
  (flet ((batch (name mesh layout source)
           (let* ((bytes (octets))
                  (count (funcall source (lambda (&rest row) (apply #'floats bytes row)))))
             (lisp-graphics/render:draw host name :pass name :mesh mesh :layout layout
                                       :instances count :data bytes))))
    (batch "objects" "unit" "units" (lambda (emit) (geo:emit-blocks (pic:plain-shapes world) selection emit)))
    (batch "surfaces" "facet" "surface-data" (lambda (emit) (geo:emit-surfaces world selection emit)))
    (when (some #'pic:picture-of (world-actors world))
      (lisp-graphics/render:use-image host (pic:current-image (pic:atlas-for world)))
      (batch "pictures" "facet" "picture-data" (lambda (emit) (pic:emit-pictures world selection emit)))))
  (when *rig*
    (loop with actors = (lisp-graphics/scene/rig:figures world)
          for slot in lisp-graphics/scene/rig::*slots* for actor = (pop actors) do
      (when actor
        (lisp-graphics/render:pose host slot (lisp-graphics/scene/rig:figure-palette actor world original)))
      (lisp-graphics/render:draw host slot :pass slot :mesh "figure" :layout "figures"
                                :instances (if actor 1 0)
                                :data (lisp-graphics/scene/rig::placement actor selection review)))))

(defvar *declared* (make-hash-table :test 'equal))
(lisp-graphics/app/runtime:register-local '*declared* (lambda (backend symbol) (declare (ignore backend symbol)) (make-hash-table :test 'equal)))
(defun declared-sound (name)
  "Declare the resource NAME as a sound, again if it changed, and return its name there."
  (let ((title (format nil "scene/~(~A~)" name)) (stamp (list (namestring (resource:as name :sound)) (resource:revision name))))
    (unless (equal stamp (gethash title *declared*))
      (lisp-graphics/audio:sound title :clips (list (lisp-graphics/audio:file-octets name)) :bus "music" :mime "audio/wav")
      (setf (gethash title *declared*) stamp))
    title))
(defmethod lisp-graphics/core:render ((scene world-scene) (host lisp-graphics/app:context))
  (when (lisp-graphics/app/runtime:running-p host)
    (lisp-graphics/render:draw-world host (live-world scene) :camera (camera scene)
                                    :selection (selection scene) :review (review scene)
                                    :original (original scene))
    (when (playing scene)
      (loop for (path name position gain radius) in (sound:playing-sounds (live-world scene))
            do (lisp-graphics/audio:emit host path (declared-sound name) :position position :gain gain :ref radius)))))
