(in-package #:lisp-graphics/studio/native)

;; A take belongs to one project. Rebuilding replaces its adapter, so the
;; previous build is only sampled, never advanced with new definitions.
(defstruct take-session run source previous presets divergence)
(defvar *take-session* nil)
(defvar *take-view* nil)
(defvar *take-error* nil)

(defun reset-take ()
  (setf *take-session* nil *take-view* nil *take-error* nil))

(defun take-encode (value)
  (lisp-graphics/studio/objects:encode value))

(defun take-select (run source previous presets tick)
  (let* ((comparison (if (eq run source) previous source))
         (delta (when comparison (lisp-graphics/studio/replay:compare-runs comparison run))))
    (lisp-graphics/studio/replay:seek run tick)
    (setf *take-session*
          (make-take-session :run run :source source :previous previous :presets presets
                             :divergence (when delta (field delta "firstDivergence"))))))

(defun take-build ()
  "The trusted project hook returns a fresh recording and optionally a
sequence of suggested JSON inputs. Project document strings are never run."
  (let* ((hook (or (production-hook :take) (error "No replay scenario registered")))
         (old (when *take-session* (take-session-source *take-session*)))
         (tick (if old (lisp-graphics/studio/replay:cursor (take-session-run *take-session*)) 1)))
    (multiple-value-bind (run presets) (funcall hook)
      (unless (and (not (eq run old)) (plusp (lisp-graphics/studio/replay:duration run)))
        (error "Return a fresh recording with at least one step"))
      (when (stringp presets) (error "Supply a sequence of suggested inputs"))
      (take-select run run old (map 'vector #'take-encode presets)
                   (min tick (lisp-graphics/studio/replay:duration run))))))

(defun take-edit (req)
  (let* ((session (or *take-session* (error "Build a replay first")))
         (run (take-session-run session))
         (source (take-session-source session))
         (tick (lisp-graphics/studio/replay:cursor run))
         (end (lisp-graphics/studio/replay:duration run))
         (key (field req "key")))
    (cond
      ((equal key "branch")
       (when (zerop tick) (error "Select a recorded input to replace"))
       (when (equal "capture" (lisp-graphics/studio/replay:capability run))
         (error "Captured observations have no simulation to branch"))
       (let* ((value (json:parse (field req "value")))
              (other (lisp-graphics/studio/replay:branch run tick value)))
         (take-select other source (take-session-previous session) (take-session-presets session) tick)))
      ((equal key "restore")
       (take-select source source (take-session-previous session) (take-session-presets session) tick))
      (t
       (lisp-graphics/studio/replay:seek
        run (cond ((equal key "rewind") 0)
                  ((equal key "back") (max 0 (1- tick)))
                  ((equal key "step") (min end (1+ tick)))
                  ((equal key "end") end)
                  ((equal key "seek")
                   (let ((to (field req "tick")))
                     (unless (and (realp to) (= to (round to))) (error "Choose an integer tick"))
                     (round to)))
                  (t (error "Unknown replay action"))))))))

(defun take-command (req)
  "Run creation, verification and branching happen only on explicit commands."
  (handler-bind ((error (lambda (e) (setf *take-error* (princ-to-string e)))))
    (if (equal (field req "key") "build") (take-build) (take-edit req))
    (setf *take-view* nil *take-error* nil)))

(defun take-fields (row)
  (when row
    (let ((obs (field row "observation")))
      (if (hash-table-p obs) obs (object "observation" obs)))))

(defun take-diff (left right)
  ;; Preserve false, null and absent fields as distinct values. Nested objects
  ;; use the same canonical ordering as compare-runs.
  (let* ((a (take-fields left)) (b (take-fields right))
         (keys (union (when a (alexandria:hash-table-keys a))
                      (when b (alexandria:hash-table-keys b)) :test #'equal)))
    (labels ((show (fields k)
               (if (and fields (nth-value 1 (gethash k fields))) (take-encode (field fields k)) ""))
             (row (name before after)
               (object "field" name "before" before "after" after "changed" (flag (not (equal before after))))))
      (coerce
       (list* (row "Input" (show left "input") (show right "input"))
              (row "Seconds" (show left "seconds") (show right "seconds"))
              (loop for k in (sort keys #'string<) collect (row k (show a k) (show b k))))
       'vector))))

(defun take-row (run tick)
  (when (and run (<= 1 tick (lisp-graphics/studio/replay:duration run)))
    (lisp-graphics/studio/replay:sample run tick)))

(defun take-inspector (session)
  (let* ((run (take-session-run session))
         (source (take-session-source session))
         (branch (not (eq run source)))
         (reference (if branch source (take-session-previous session)))
         (tick (lisp-graphics/studio/replay:cursor run)) (end (lisp-graphics/studio/replay:duration run))
         (row (take-row run tick)) (start (max 1 (min (- tick 5) (- end 10)))))
    (object
     "info" (lisp-graphics/studio/replay:describe-run run)
     "reference" (when reference (lisp-graphics/studio/replay:describe-run reference))
     "branch" (flag branch) "presets" (take-session-presets session)
     "first" (or (take-session-divergence session) 0)
     "input" (if row (take-encode (field row "input")) "")
     "steps" (coerce (loop for i from start to (min end (+ start 10))
                           collect (object "tick" i "input" (take-encode (field (take-row run i) "input"))))
                     'vector)
     "change" (take-diff (take-row run (1- tick)) row)
     "comparison" (when reference (take-diff (take-row reference tick) row)))))

(defun take-state ()
  ;; Avoid copying observations for every unrelated editor action.
  (let ((view (or *take-view*
                  (setf *take-view* (if *take-session* (take-inspector *take-session*) (object))))))
    (setf (gethash "available" view) (flag (production-hook :take))
          (gethash "error" view) (or *take-error* ""))
    view))
