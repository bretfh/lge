(defpackage #:lisp-graphics/studio/recipes
  (:use #:cl #:lisp-graphics/scene #:lisp-graphics/studio/model)
  (:local-nicknames (#:json #:com.inuoe.jzon) (#:s #:lisp-graphics/scene/display))
  (:export #:connect #:disconnect #:operations #:recipe-command-p #:evaluate
           #:reach-enabled-p #:solve #:reach-label))
(in-package #:lisp-graphics/studio/recipes)

(defvar *operations* #())
(defvar *evaluate* nil)
(defvar *reach* nil)
(defun reach-enabled-p ()
  "Return the compatible wrist solver descriptor, or NIL when disconnected."
  *reach*)

(defun operations ()
  "Return descriptors of compatible mesh generators available in Files."
  *operations*)

(defun connect (descriptors function)
  "Separate the generator menu from the optional rig operation."
  (setf *reach* (find-if (lambda (d)
                           (and (equal (identity-of d) "control/reach") (eql (field d "version") 1)
                                (equal (field d "output") "wrist-rotations/1")
                                (equal (field d "frame") "Y-up")
                                (equal (field d "inputMode") "embedded")))
                         descriptors))
  (setf *operations*
        (remove-if-not
         (lambda (d)
           (and (equal (field d "frame") "Y-up") (equal (field d "output") "triangle-mesh/1")
                (equal (field d "effects") "none") (zerop (length (field d "inputs")))
                (every (lambda (p) (member-of (field p "type") '("integer" "number")))
                       (field d "fields"))))
         descriptors)
        *evaluate* function))

(defun disconnect ()
  "Clear the editor's provider callbacks without changing baked resources."
  (setf *operations* #() *evaluate* nil *reach* nil))

(defun lookup (op) (find op (operations) :key #'identity-of :test #'equal))
(defun source () (if (field (node) "source") (root (field (node) "source")) (node)))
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
    (unless *reach* (error "Reach provider unavailable"))
    (return-from prepare (values *reach* (lisp-graphics/studio/reach:recipe req) (snapshot-id))))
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
  (let ((op (or *reach* (error "Reach provider unavailable"))))
    (verify-result op (funcall *evaluate* recipe))))

(defun reach-label (result)
  "Describe a committed wrist target and flag any reach clamp for the user."
  (if (eq t (field (field result "measurements") "reach_clamped"))
      "Key arm at reach limit (target out of range)" "Key arm at wrist target"))

(defun publish (op req result expected)
  (unless (and (not (run-id *work*)) (not (gesture *work*)) (equal expected (snapshot-id)))
    (error "Discarded stale build. The project or selection changed."))
  (verify-result op result)
  (commit (if (equal (field req "op") "reach")
              (reach-label result)
              (format nil "Build ~A" (field op "label")))
          (lambda ()
            (cond ((equal (field req "op") "reach") (lisp-graphics/studio/reach:apply-result req result))
                  ((equal (field req "op") "generate") (add-mesh (field op "label") result))
                  (t (setf (gethash "asset" (source)) result))))))

(defun evaluate (req)
  "Take a snapshot and publish under the scene lock. Never hold it across a worker call."
  (multiple-value-bind (op recipe expected)
      (bordeaux-threads:with-lock-held ((s:scene-lock *game*)) (prepare req))
    (let ((result (funcall *evaluate* recipe)))
      (bordeaux-threads:with-lock-held ((s:scene-lock *game*))
        (publish op req result expected)))))

(defun uses (id)
  (loop for scene across (field (document *work*) "scenes")
        sum (count id (field scene "nodes") :key (lambda (n) (field n "source")) :test #'equal)))
