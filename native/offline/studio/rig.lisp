(load "src/scene/animation.lisp")
(in-package #:lisp-graphics/offline/studio)

;; The build validated this exact rig revision. Placement and skinning have
;; their own draw slots. PLAY:ADVANCE drives figures with a movement clip.
(register-kind (getf *scene* :rig) nil)

(defvar *clips*
  (loop for (index . data) in (getf *scene* :clips)
        collect (cons index (lisp-graphics/offline:make-clip data))))
;; Release boxed input channel lists before saving the image.
(setf *scene* (copy-list *scene*))
(remf *scene* :clips)

(defstruct figure actor clip keys base time move move-keys
  (row (make-array 11 :element-type 'single-float)))
(defvar *figures* nil)

(defun reset-figures (initial seed)
  (restart-scene initial seed)
  (let ((base 32))
    (setf *figures*
          (loop for path in (getf *scene* :figures)
                for spec in (getf *scene* :palettes)
                for a = (locate *world* path)
                for clip = (cdr (assoc (property a "clip") *clips*))
                for index = (property a "moveClip")
                collect (make-figure :actor a :clip clip :base base
                                     :keys (lisp-graphics/scene/animation:corrections a)
                                     :move (cdr (assoc index *clips*))
                                     :move-keys (when (player-p a)
                                                  (lisp-graphics/scene/animation:corrections a index)))
                do (incf base (* 16 (second spec))))))
  (values))

(defun placement (i)
  (let* ((figure (nth i *figures*)) (row (figure-row figure)) (emit (writer row)))
    (lisp-graphics/scene/animation:emit-placement (figure-actor figure) emit)
    (funcall emit -1 -1 0)
    row))

(defun sample-figure (figure clip time keys)
  (let ((phase (/ time (first clip))))
    (lisp-graphics/offline:sample-pose
     clip time *matrices* (figure-base figure)
     (unless (zerop (hash-table-count keys))
       (lambda (joint trs)
         (lisp-graphics/scene/animation:correct-joint trs 0 (gethash joint keys) phase))))))

(defvar *moving-trs* (make-array 10 :element-type 'single-float))
(defun blend-figure (figure idle-time move-time weight)
  ;; Both clips use this skeleton, in the same joint order. Correct each
  ;; local transform before blending, then compose the hierarchy just once.
  (let* ((idle (figure-clip figure)) (move (figure-move figure))
         (tracks (fourth move)) (idle-phase (/ idle-time (first idle)))
         (move-phase (/ move-time (first move)))
         (now (mod (float move-time 1.0) (first move))))
    (lisp-graphics/offline:sample-pose
     idle idle-time *matrices* (figure-base figure)
     (lambda (joint trs)
       (lisp-graphics/offline::sample-track (pop tracks) now *moving-trs*)
       (lisp-graphics/scene/animation:correct-joint trs 0 (gethash joint (figure-keys figure)) idle-phase)
       (lisp-graphics/scene/animation:correct-joint *moving-trs* 0 (gethash joint (figure-move-keys figure)) move-phase)
       (lisp-graphics/scene/animation:blend-joint trs 0 *moving-trs* 0 weight)))))

(defun frame-matrices ()
  (dolist (figure *figures* *matrices*)
    (let* ((a (figure-actor figure)) (idle (figure-clip figure))
           (weight (state a "moveWeight"))
           (time (lisp-graphics/scene/animation:clip-time a *world* (first idle))))
      (cond ((plusp weight)
             (setf (figure-time figure) nil)
             (let* ((move (figure-move figure))
                    (now (lisp-graphics/scene/animation:move-time a (first move))))
               (if (= weight 1)
                   (sample-figure figure move now (figure-move-keys figure))
                   (blend-figure figure time now weight))))
            ((not (eql time (figure-time figure)))
             (sample-figure figure idle time (figure-keys figure))
             (setf (figure-time figure) time))))))

(lisp-graphics/offline:install-graph
 :reset #'reset-figures :advance #'tick :input #'input :matrices #'frame-matrices
 :streams (append (list #'blocks #'surfaces)
                  (loop for path in (getf *scene* :figures) for i from 0
                        collect (let ((index i)) (lambda () (placement index))))))
