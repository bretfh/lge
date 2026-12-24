(load "src/scene/document.lisp")
(load "src/scene/play.lisp")
(load "src/scene/geometry.lisp")
(defpackage #:lisp-graphics/offline/studio
  (:use #:cl #:lisp-graphics/scene/document #:lisp-graphics/scene/play #:lisp-graphics/scene/geometry)
  (:import-from #:lisp-graphics/offline #:*scene*)
  (:export #:*world* #:input))
(in-package #:lisp-graphics/offline/studio)

(defvar *world* nil)
(defvar *keys* nil)
(defvar *camera* nil)
(defvar *matrices*
  (make-array (+ 32 (loop for spec in (getf *scene* :palettes) sum (* 16 (second spec))))
              :element-type 'single-float))
(defvar *blocks* (make-array (* 11 (getf *scene* :blocks)) :element-type 'single-float))
(defvar *facets* (make-array (* 13 (getf *scene* :facets)) :element-type 'single-float))
(defvar *surface-dirty* t)

;; In a packaged scene only players change their transforms. Reuse stationary
;; Box rows for rendering and collision, leaving Studio's live registry alone.
(defvar *fixed-boxes* (make-hash-table :test #'eq))
(defvar *draw-box* (kind-draw (kind-of "Box")))
(defun draw-box (actor)
  (or (gethash actor *fixed-boxes*) (funcall *draw-box* actor)))
(setf (kind-draw (kind-of "Box")) #'draw-box)

(defun cache-boxes (world)
  (clrhash *fixed-boxes*)
  (dolist (a (world-actors world))
    (when (and (equal (actor-kind a) "Box")
               (loop for up = (actor-parent a) then (actor-parent up) while up
                     never (player-p up)))
      (setf (gethash a *fixed-boxes*) (funcall *draw-box* a)))))

(defun restore-world (records)
  (let ((index (object)) (actors nil))
    (dolist (row records)
      (destructuring-bind (id kind parent target props mesh) row
        (declare (ignore target))
        (let ((a (lisp-graphics/scene/document::make-actor
                  :path id :kind kind :parent (when parent (field index parent))
                  :properties (apply #'object props)
                  :asset (when mesh (object "artifact" (apply #'object mesh))))))
          (setf (gethash id index) a)
          (push a actors))))
    (dolist (row records)
      (when (fourth row)
        (setf (actor-target (field index (first row))) (field index (fourth row)))))
    (lisp-graphics/scene/document::make-world :actors (nreverse actors) :index index)))

(defun update-view ()
  (multiple-value-bind (view projection) (view-matrices *camera*)
    (dotimes (i 16)
      (setf (aref *matrices* i) (float (aref view i) 1.0)
            (aref *matrices* (+ i 16)) (float (aref projection i) 1.0)))))

(defun restart-scene (initial seed)
  (declare (ignore initial seed))
  (setf *keys* nil *surface-dirty* t *camera* (copy-seq (getf *scene* :camera))
        *world* (restore-world (getf *scene* :actors)))
  (cache-boxes *world*)
  (update-view))

(defun input (event code unused)
  (declare (ignore unused))
  ;; SDL physical scancodes. Zero signals a lost window focus.
  (let ((key (case code (4 "KeyA") (7 "KeyD") (22 "KeyS") (26 "KeyW"))))
    (cond ((equal event "look") (incf (aref *camera* 3) (* code .007)) (update-view))
          ((equal event "keydown")
           (case code
             (8 (trigger *world*))
             (21 (lisp-graphics/offline:start))
             ((81 82)
              (setf (aref *camera* 2)
                    (min 4000.0 (max 1.0 (* (aref *camera* 2) (if (= code 81) 1.2 (/ 1.2))))))
              (update-view))
             (otherwise (when key (pushnew key *keys* :test #'equal)))))
          ((equal event "keyup")
           (setf *keys* (unless (zerop code) (remove key *keys* :test #'equal)))))))

(defun tick (seconds)
  (when (and *keys* (getf *scene* :moving-mesh)) (setf *surface-dirty* t))
  (advance *world* seconds *keys*))

(defun writer (buffer)
  (let ((i 0))
    (lambda (&rest values)
      (dolist (v values)
        (setf (aref buffer i) (float v 1.0))
        (incf i)))))

(defun blocks ()
  (emit-blocks (shapes *world*) nil (writer *blocks*))
  *blocks*)

(defun surfaces ()
  (when *surface-dirty*
    (emit-surfaces *world* nil (writer *facets*))
    (setf *surface-dirty* nil))
  *facets*)

(unless (getf *scene* :rig)
  (lisp-graphics/offline:install-graph :reset #'restart-scene :advance #'tick :input #'input
                              :matrices (lambda () *matrices*) :streams (list #'blocks #'surfaces)))
