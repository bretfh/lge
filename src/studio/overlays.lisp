(defpackage #:lisp-graphics/studio/overlays
  (:use #:cl #:lisp-graphics/scene #:lisp-graphics/studio/model)
  (:local-nicknames (#:reach #:lisp-graphics/studio/reach))
  (:import-from #:lisp-graphics/studio/viewport #:map-axes)
  (:import-from #:lisp-graphics/studio/pose #:bend #:axis-directions #:projected-joints
                #:dragging-p #:stroke-goal #:stroke-limited #:stroke-handle)
  (:export #:axes))
(in-package #:lisp-graphics/studio/overlays)

(defun at-point (p)
  (format nil "translate(~,3F ~,3F)" (car p) (cdr p)))

(defun line-between (p q)
  (format nil "M~,3F ~,3F L~,3F ~,3F" (car p) (cdr p) (car q) (cdr q)))

(defun handles (points actor wrist bend)
  (let* ((w (aref points wrist)) (e (aref points bend)) (cam (camera *work*))
         (angle (- (nth-value 3 (position-of actor)) (aref cam 3)))
         (drag (when (dragging-p) (gesture *work*))) (goal (and drag (stroke-goal drag))))
    (spinneret:with-html
      (when goal
        (:g :class "guide" :style (if (stroke-limited drag) "stroke:#ff796e" "stroke:#ffdfa3")
          (:path :d (line-between (if (equal (stroke-handle drag) "pole") e w) goal)
                 :style "stroke-dasharray:4 4")
          (:path :transform (at-point goal) :d "M-5 -5 L5 5 M5 -5 L-5 5")))
      (:g :transform (at-point w)
        (loop for (name x y colour) in (axis-directions angle (aref cam 4))
              when (>= (+ (* x x) (* y y)) .02) do
          (:path :data-handle name :class "axis-handle" :style (format nil "fill:~A" colour)
                 :transform (format nil "rotate(~,3F)" (* 180 (/ (atan y x) pi)))
                 :d "M15 -1.8 H54 V-6 L68 0 54 6 V1.8 H15Z"))
        (:path :class "wrist" :data-handle "wrist" :id "wrist-handle"
               :d "M-11 0 A11 11 0 1 1 11 0 A11 11 0 1 1 -11 0Z"))
      (:path :class "pole" :data-handle "pole" :id "pole-handle"
             :transform (at-point e) :d "M0 -10 L10 0 0 10 -10 0Z"))))

(defun overlay ()
  "Generate SVG joint targets and any enabled arm handles from the sampled pose."
  (let* ((actor (actor-at)) (names (field (rig-info) "joints"))
         (parents (field (rig-info) "parents")) (wrist (joint *work*)) (bend (bend))
         (chain (when bend (member bend (reach:path-to wrist))))
         (points (projected-joints actor)))
    (spinneret:with-html-string
      (when chain
        (:g :class "chain"
          (dolist (k chain)
            (:path :d (line-between (aref points (aref parents k)) (aref points k))))))
      (:g :class "bones"
        (loop for p across points for parent across parents for k from 0
              when (and (>= parent 0) (not (member k chain))) do
                (:path :d (line-between (aref points parent) p))))
      (loop for p across points for name across names for k from 0
            unless (and bend (or (= k wrist) (= k bend))) do
        (:path :data-joint k :aria-label name :transform (at-point p)
               :class (cond ((= k wrist) "selected-joint") ((member k chain) "helper") (t "joint"))
               :d "M-4 0 A4 4 0 1 1 4 0 A4 4 0 1 1 -4 0Z"
               (:title name)))
      (when bend (handles points actor wrist bend)))))

(defun axes ()
  "Return SVG for the active move or pose tool, or NIL when no overlay is needed."
  (when (lisp-graphics/studio/pose:active-p) (return-from axes (overlay)))
  (when (and (equal "move" (tool *work*)) (null (run-id *work*)))
    (spinneret:with-html-string
      (map-axes
       (lambda (axis x y dx dy color)
         (spinneret:with-html
           (:g :transform (format nil "translate(~,3F ~,3F)" (+ 500 (* 1000 x)) (+ 312.5 (* 1000 y)))
             (:path :data-axis axis :style (format nil "fill:~A" color)
                    :transform (format nil "rotate(~,3F)" (* 180 (/ (atan dy dx) pi)))
                    :d "M0 -1.4 H46 V-5 L60 0 46 5 V1.4 H0Z"))))))))
