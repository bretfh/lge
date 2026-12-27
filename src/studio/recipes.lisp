(defpackage #:lisp-graphics/studio/recipes
  (:use #:cl #:lisp-graphics/scene #:lisp-graphics/studio/model)
  (:import-from #:lisp-graphics/studio/commands #:submit-edit)
  (:local-nicknames (#:json #:com.inuoe.jzon) (#:s #:lisp-graphics/scene/display) (#:shape #:lisp-graphics/studio/shape) (#:provider #:lisp-graphics/provider))
  (:export #:connect #:disconnect #:connected #:operations #:recipe-command-p #:evaluate #:submit #:finish
           #:reach-enabled-p #:solve #:reach-label))
(in-package #:lisp-graphics/studio/recipes)

(defvar *connected* (list (provider:connect :shapes) (provider:connect :arms)))
(defun connected () "The providers in use, in the order they were connected." *connected*)
(defun connect (provider)
  "Use what PROVIDER can do in the editor."
  (setf *connected* (append (remove provider *connected*) (list provider)))
  provider)
(defun disconnect (&optional (provider nil given))
  "Stop PROVIDER, or all of them. What they made stays."
  (dolist (each (if given (list provider) *connected*))
    (setf *connected* (remove each *connected*))
    (provider:disconnect each)))

(defun reach-p (d)
  (and (equal (identity-of d) "control/reach") (eql (field d "version") 1) (equal (field d "output") "wrist-rotations/1")
       (equal (field d "frame") "Y-up") (equal (field d "inputMode") "embedded")))
(defun mesh-p (d)
  (and (equal (field d "frame") "Y-up") (equal (field d "output") "triangle-mesh/1")
       (equal (field d "effects") "none") (zerop (length (field d "inputs")))
       (every (lambda (p) (member-of (field p "type") '("integer" "number"))) (field d "fields"))))
(defun provided (test) (loop for provider in *connected* append (remove-if-not test (coerce (provider:operations provider) 'list))))
(defun reach-enabled-p ()
  "The description of the wrist solver in use, the one connected last."
  (first (last (provided #'reach-p))))
(defun operations ()
  "Descriptions of the mesh generators the connected providers have."
  (coerce (provided #'mesh-p) 'vector))
(defun provider-of (op)
  (or (find-if (lambda (provider) (find op (provider:operations provider))) *connected*) (error "The provider of ~A is gone" (identity-of op))))

(defun lookup (op) (find op (operations) :key #'identity-of :test #'equal))
(defun recipe-command-p (op)
  "True for commands that require a provider call outside the scene lock."
  (member-of op '("generate" "parameter" "rebuild" "reach")))

(defun fresh (op)
  (object "operation" (identity-of op) "version" (field op "version") "parameters" (object)))

(defun snapshot-id ()
  (list (scene-id *work*) (selected *work*) (joint *work*) (original *work*)
        (writer *work*) (lisp-graphics/studio/core:generation (writer *work*))))

(defun prepare (req)
  (when (or (run-id *work*) (gesture *work*)) (error "Finish the current action before building"))
  (when (equal (field req "op") "reach")
    (return-from prepare (values (or (reach-enabled-p) (error "Reach provider unavailable")) (lisp-graphics/studio/reach:recipe req) (snapshot-id))))
  (let* ((action (field req "op")) (create (equal action "generate"))
         (asset (unless create (field (source) "asset")))
         (id (if create (field req "key") (field (field asset "recipe") "operation")))
         (op (or (lookup id) (error "Provider unavailable for ~A" id)))
         (recipe (if create (fresh op) (json:parse (json:stringify (field asset "recipe"))))))
    (when (equal action "parameter")
      (unless (and (eql (field recipe "version") (field op "version"))
                   (equal (field asset "implementation") (field op "implementation")))
        (error "Rebuild with the loaded provider before changing the recipe"))
      (setf (gethash (field req "key") (field recipe "parameters")) (num (field req "value"))))
    (values op recipe (snapshot-id))))

(defun verify-result (op result)
  (let ((recipe (field result "recipe")))
    (unless (and (equal (field op "implementation") (field result "implementation"))
                 (equal (identity-of op) (field recipe "operation"))
                 (equal (field op "version") (field recipe "version")))
      (error "Unexpected provider or schema in build result")))
  result)

(defun solve (recipe)
  "Evaluate a sampled wrist recipe and check its provider identity and schema."
  (let ((op (or (reach-enabled-p) (error "Reach provider unavailable"))))
    (verify-result op (provider:perform (provider-of op) (identity-of op) recipe nil))))

(defun reach-label (result)
  "Describe a committed wrist target and flag any reach clamp for the user."
  (if (eq t (field (field result "measurements") "reach_clamped"))
      "Key arm at reach limit (target out of range)" "Key arm at wrist target"))

(defun publish (op req result expected)
  (unless (and (not (run-id *work*)) (not (gesture *work*)) (equal expected (snapshot-id)))
    (error "Discarded stale build. The project or selection changed."))
  (verify-result op result)
  (let ((label (format nil "Build ~A" (field op "label"))))
    (cond ((equal (field req "op") "reach") (lisp-graphics/studio/reach:apply-result (reach-label result) req result))
          ((equal (field req "op") "generate")
           (submit-edit (object "op" "mesh" "label" label "name" (field op "label") "asset" result)))
          (t (let* ((asset (shape:carry (field (source) "asset") result)) (lost (length (shape:lost-edits asset))))
               (submit-edit (object "op" "asset" "label" label "asset" asset))
               (when (plusp lost) (note (format nil "~D of your edits ~:*~[~;has~:;have~] no matching face on this shape. ~:*~[~;It comes~:;They come~] back with it." lost))))))))

(defclass build (provider:job)
  ((request :initarg :request :reader build-request) (op :initarg :op :reader build-op) (expected :initarg :expected :reader build-expected)))
(defun submit (req)
  "Start a build and return its job. Call FINISH with it when it ends."
  (multiple-value-bind (op recipe expected)
      (lisp-graphics/implementation:with-mutex ((s:scene-lock *game*)) (prepare req))
    (let ((provider (provider-of op)))
      (provider:start-job (make-instance 'build :provider provider :operation (field op "label") :inputs recipe :request req :op op :expected expected)
                          (lambda (job) (provider:perform provider (identity-of op) recipe job))))))
(defun finish (job)
  "Put what JOB made into the scene, unless the scene has moved on."
  (let ((result (provider:result job)))
    (lisp-graphics/implementation:with-mutex ((s:scene-lock *game*))
      (publish (build-op job) (build-request job) result (build-expected job)))))
(defun evaluate (req)
  "Build and put the result into the scene before returning."
  (finish (provider:wait (submit req))))

(defun uses (id)
  (loop for scene across (field (document *work*) "scenes")
        sum (count id (field scene "nodes") :key (lambda (n) (field n "source")) :test #'equal)))
