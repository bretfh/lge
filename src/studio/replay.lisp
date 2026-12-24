(defpackage #:lisp-graphics/studio/replay
  (:use #:cl #:lisp-graphics/scene)
  (:local-nicknames (#:o #:lisp-graphics/studio/objects) (#:c #:lisp-graphics/studio/core))
  (:documentation "Isolated scenario timelines. One owner serializes each recording and its adapter callbacks.")
  (:export #:make-adapter #:start #:append-step #:seek #:describe-run #:sample #:state
           #:branch #:compare-runs #:fixed-pose #:cursor #:duration #:capability #:recording
           #:profile-summary))
(in-package #:lisp-graphics/studio/replay)

(defstruct (adapter (:constructor %adapter)) name build create advance observe save restore state)
(defstruct (run (:constructor %run)) adapter id revision seed world (tick 0) (stride 30)
  (limit 3600) (frames (make-array 0 :adjustable t :fill-pointer 0)) checkpoints
  (verified nil) (fallback nil) (image c::*image-revision*))

(defmethod print-object ((run run) stream)
  (print-unreadable-object (run stream :type t)
    (format stream "~A at ~D / ~D" (adapter-name (run-adapter run)) (run-tick run) (length (run-frames run)))))

(defun make-adapter (name build create advance observe &key save restore (state #'identity))
  "Define a trusted scenario on build ID BUILD. CREATE accepts a seed and
returns a new world. ADVANCE takes world, seconds and recorded input. OBSERVE
returns detached JSON state, including all fields needed to detect divergence.
STATE projects the simulation object into the read-only value borrowed by a
presenter. Optional SAVE and RESTORE must round-trip independent snapshots. Omit both
for replay from the beginning. With no CREATE or ADVANCE supply captured
observations as inputs and use NIL for all three callbacks."
  (unless (and (functionp state) (stringp name) (plusp (length name)) (stringp build) (plusp (length build))
               (or (every #'functionp (list create advance observe))
                   (not (or create advance observe save restore)))
               (or (not (or save restore)) (and (functionp save) (functionp restore))))
    (error "Incomplete replay adapter"))
  (%adapter :name name :build build :create create :advance advance :observe observe :save save :restore restore :state state))

(defun cursor (run)
  "Selected tick, with zero denoting the initial world."
  (run-tick run))

(defun duration (run)
  "Number of recorded steps, including zero-time external events."
  (length (run-frames run)))

(defun state (run)
  "Borrow the current world for display only. The next seek can replace it."
  (funcall (adapter-state (run-adapter run)) (run-world run)))

(defun capability (run)
  "Return capture, replay or seek. Checkpoint support is advertised only after verified restoration."
  (cond ((not (adapter-create (run-adapter run))) "capture")
        ((and (run-verified run) (not (run-fallback run))) "seek")
        (t "replay")))

(defun start (adapter revision &key (seed 0) (stride 30) (limit 3600))
  "Open a private run at REVISION. STRIDE controls checkpoint spacing.
LIMIT bounds retained observations. Only the last eight checkpoints are kept."
  (unless (and (stringp revision) (integerp seed) (plusp stride) (integerp stride)
               (typep limit '(integer 1 100000))) (error "Invalid recording options"))
  (let ((create (adapter-create adapter)))
    (%run :adapter adapter :revision revision :id (c::token) :seed seed :stride stride :limit limit
          :world (when create (funcall create seed)))))

(defun describe-run (run)
  "Return the run identity, capabilities, recording extent and any recovery reason."
  (let ((a (run-adapter run)))
    (object "run" (run-id run) "scenario" (adapter-name a) "build" (adapter-build a)
            "revision" (run-revision run) "seed" (run-seed run) "tick" (cursor run)
            "steps" (duration run) "capability" (capability run) "fallback" (or (run-fallback run) "")
            "checkpoints" (map 'vector #'car (run-checkpoints run)))))

(defun copy-value (value)
  (typecase value
    (hash-table (let ((data (object)))
                  (maphash (lambda (k v) (setf (gethash (copy-seq k) data) (copy-value v))) value) data))
    (string (copy-seq value))
    (vector (if (eq (array-element-type value) t) (map 'vector #'copy-value value) (copy-seq value)))
    (t value)))

(defun sample (run &optional (tick (cursor run)))
  "Copy the observation, timing, input and identity for one recorded tick."
  (unless (and (integerp tick) (<= 1 tick (duration run))) (error "No such recorded tick"))
  (copy-value (aref (run-frames run) (1- tick))))

(defun recording (run)
  "Export a detached chronological input and observation log, including its build and seed."
  (let ((out (describe-run run)))
    (setf (gethash "frames" out) (copy-value (run-frames run))) out))

(defun check-run (run)
  (unless (equal (run-image run) c::*image-revision*)
    (error "Live definitions changed. Open a fresh recording.")))

(defun checkpoint (run)
  (let ((save (adapter-save (run-adapter run))))
    (when (and save (not (run-fallback run)) (zerop (mod (cursor run) (run-stride run))))
      (handler-case
          (let ((entry (cons (cursor run) (funcall save (run-world run)))))
            (push entry (run-checkpoints run))
            (when (> (length (run-checkpoints run)) 8) (setf (cdr (nthcdr 7 (run-checkpoints run))) nil)))
        (error () (setf (run-checkpoints run) nil (run-fallback run) "Checkpoint unavailable"))))))

(defun evaluate-step (a world seconds input)
  (if (adapter-advance a)
      (progn (funcall (adapter-advance a) world seconds (copy-value input))
             (funcall (adapter-observe a) world))
      input))

(defun cpu-us ()
  #+linux
  (multiple-value-bind (s ns) (sb-unix:clock-gettime sb-unix:clock-thread-cputime-id)
    (+ (* s 1000000) (floor ns 1000)))
  #-linux (round (* (get-internal-run-time) 1000000) internal-time-units-per-second))

(defun measured-step (run tick seconds data)
  "Measure only the original recording. Reconstruction and state comparisons
exclude profiling metadata."
  (let ((spans nil) (*child-cpu* 0))
    (declare (special *child-cpu*))
    (flet ((measure (label thunk)
             (let ((name (string label)) (start (cpu-us)) (bytes (sb-ext:get-bytes-consed))
                   (nested 0))
               (multiple-value-prog1
                   (let ((*child-cpu* 0))
                     (declare (special *child-cpu*))
                     (multiple-value-prog1 (funcall thunk) (setf nested *child-cpu*)))
                 (let ((cost (- (cpu-us) start))
                       (entry (or (assoc name spans :test #'equal)
                                  (first (push (list name 0 0 0 0) spans)))))
                   (incf *child-cpu* cost)
                   (incf (second entry))
                   (incf (third entry) cost)
                   (incf (fourth entry) (max 0 (- cost nested)))
                   (incf (fifth entry) (- (sb-ext:get-bytes-consed) bytes)))))))
      (let* ((lisp-graphics/run/trace:*observer* #'measure)
             (wall (lisp-graphics/run/trace:now)) (start (cpu-us)) (bytes (sb-ext:get-bytes-consed))
             (result (evaluate-step (run-adapter run) (run-world run) seconds data))
             (cpu (- (cpu-us) start)) (elapsed (- (lisp-graphics/run/trace:now) wall))
             (allocated (- (sb-ext:get-bytes-consed) bytes)))
        (object "tick" tick "seconds" seconds "input" data "observation" (copy-value result)
                "micros" elapsed "cpuUs" cpu "allocated" allocated
                "spans" (map 'vector
                             (lambda (e)
                               (destructuring-bind (name calls total self memory) e
                                 (object "name" name "calls" calls "cpuUs" total
                                         "selfUs" self "allocated" memory)))
                             (sort spans #'> :key #'third)))))))

(defun profile-summary (run &key (from 1) (to (duration run)) name)
  "CPU distribution and peak per bucket for a recorded interval.
NAME selects one inclusive span, counting absent steps as zero."
  (unless (and (integerp from) (integerp to) (<= 1 from to (duration run)))
    (error "Choose a nonempty range of recorded ticks"))
  (let* ((n (1+ (- to from))) (samples (make-array n)) (peak 0) (worst from)
         (sum 0) (bytes 0) (late 0) (bins (make-array (min n 40) :initial-element nil)))
    (loop for tick from from to to for i from 0
          for row = (aref (run-frames run) (1- tick))
          for scope = (if name (find name (field row "spans") :test #'equal
                                     :key (lambda (s) (field s "name"))) row)
          for cpu = (if scope (field scope "cpuUs") 0)
          for j = (floor (* i (length bins)) n) for bin = (aref bins j) do
      (when (or (null bin) (> cpu (field bin "cpuUs")))
        (setf (aref bins j) (object "tick" tick "cpuUs" cpu)))
      (when (> cpu peak) (setf peak cpu worst tick))
      (when (and (plusp (field row "seconds")) (> (field row "micros") (* 1e6 (field row "seconds"))))
        (incf late))
      (setf (aref samples i) cpu)
      (incf sum cpu)
      (when scope (incf bytes (field scope "allocated"))))
    (sort samples #'<)
    (object "count" n "meanUs" (round sum n) "meanBytes" (round bytes n)
            "p50Us" (aref samples (1- (ceiling n 2)))
            "p95Us" (aref samples (1- (ceiling (* 95 n) 100)))
            "peakUs" peak "peakTick" worst "overBudget" late "bins" bins)))

(defun append-step (run seconds input)
  "Advance the tail once. Supply seconds as a nonnegative float and
INPUT as JSON data. To change earlier input, use BRANCH."
  (check-run run)
  (unless (and (realp seconds) (<= 0 seconds 60) (= (cursor run) (duration run))
               (< (cursor run) (run-limit run))) (error "Invalid step, full recording or past cursor"))
  (let* ((data (copy-value input)) (tick (1+ (cursor run)))
         (row (measured-step run tick seconds data)))
    (vector-push-extend row (run-frames run))
    (setf (run-tick run) tick)
    (checkpoint run)
    tick))

(defun difference (expected actual &optional path)
  "Locate the first mismatch in canonical JSON order. Return a detached diagnostic."
  (labels ((report-value (x y)
             (object "path" (coerce (reverse path) 'vector)
                     "expected" (copy-value x) "actual" (copy-value y))))
    (cond
      ((and (hash-table-p expected) (hash-table-p actual))
       (let ((keys (union (loop for k being the hash-keys of expected collect k)
                          (loop for k being the hash-keys of actual collect k) :test #'equal)))
         (loop for k in (sort keys #'string<)
               thereis (difference (gethash k expected :missing) (gethash k actual :missing)
                                   (cons k path)))))
      ((or (eq expected :missing) (eq actual :missing))
       (report-value (if (eq expected :missing) "<missing>" expected)
                     (if (eq actual :missing) "<missing>" actual)))
      ((and (vectorp expected) (vectorp actual) (not (stringp expected)) (not (stringp actual)))
       (or (loop for x across expected for y across actual for i from 0
                 thereis (difference x y (cons i path)))
           (unless (= (length expected) (length actual))
             (difference (length expected) (length actual) (cons "length" path)))))
      ((not (equal (o:encode expected) (o:encode actual))) (report-value expected actual)))))

(defun reconstruct (run tick point)
  (let* ((a (run-adapter run))
         (world (if point (funcall (adapter-restore a) (cdr point))
                    (funcall (adapter-create a) (run-seed run)))))
    (loop for i from (if point (car point) 1) to tick
          for row = (aref (run-frames run) (1- i))
          for seen = (if (and point (= i (car point))) (funcall (adapter-observe a) world)
                         (evaluate-step a world (field row "seconds") (field row "input")))
          unless (equal (o:encode seen) (o:encode (field row "observation")))
            do (let ((delta (difference (field row "observation") seen))
                     (*print-length* 8) (*print-level* 5))
                 (error "Replay diverged at tick ~D in ~S. Expected ~S, received ~S"
                        i (field delta "path") (field delta "expected") (field delta "actual"))))
    world))

(defun seek (run tick)
  "Reconstruct TICK in isolation, checking every replayed observation.
Discard incompatible checkpoints and retry from zero. On divergence the
previously selected world and cursor stay intact. Capture only selects a row."
  (check-run run)
  (unless (and (integerp tick) (<= 0 tick (duration run))) (error "Tick outside recording"))
  (let* ((point (find-if (lambda (row) (<= (car row) tick)) (run-checkpoints run)))
         (world
           (when (adapter-create (run-adapter run))
             (if point
                 (handler-case
                     (prog1 (reconstruct run tick point) (setf (run-verified run) t))
                   (error ()
                     (setf (run-checkpoints run) nil (run-fallback run) "Checkpoint failed verification")
                     (reconstruct run tick nil)))
                 (reconstruct run tick nil)))))
    (setf (run-world run) world (run-tick run) tick)
    (when (plusp tick) (sample run))))

(defun branch (run tick replacement)
  "Replay with changed input at TICK. Retain the original, sharing only
immutable checkpoints strictly before the first changed step."
  (check-run run)
  (unless (and (integerp tick) (<= 1 tick (duration run))) (error "Unknown branch tick"))
  (let ((other (start (run-adapter run) (run-revision run) :seed (run-seed run)
                      :limit (run-limit run) :stride (run-stride run))))
    (loop for i below (1- tick) do (vector-push-extend (aref (run-frames run) i) (run-frames other)))
    (setf (run-checkpoints other)
          (loop for point in (run-checkpoints run) when (< (car point) tick) collect point))
    (seek other (1- tick))
    (loop for i from tick to (duration run) for row = (aref (run-frames run) (1- i))
          do (append-step other (field row "seconds") (if (= i tick) replacement (field row "input"))))
    other))

(defun compare-runs (left right)
  "Compare synchronized ticks and step lengths, excluding machine costs.
Report the first different observation or clock and retain both recordings."
  (let* ((n (min (duration left) (duration right)))
         (first (or (loop for i below n for a = (aref (run-frames left) i) for b = (aref (run-frames right) i)
                          unless (and (= (field a "seconds") (field b "seconds"))
                                      (equal (o:encode (field a "observation")) (o:encode (field b "observation"))))
                            return (1+ i))
                    (unless (= (duration left) (duration right)) (1+ n)))))
    (let ((out (object "left" (run-id left) "right" (run-id right)
                       "common" n "firstDivergence" (or first 0))))
      (when first
        (setf (gethash "difference" out)
              (if (> first n)
                  (difference (duration left) (duration right) '("duration"))
                  (let ((a (aref (run-frames left) (1- first))) (b (aref (run-frames right) (1- first))))
                    (if (= (field a "seconds") (field b "seconds"))
                        (difference (field a "observation") (field b "observation"))
                        (difference (field a "seconds") (field b "seconds") '("seconds")))))))
      out)))

(defun fixed-pose (run tick evaluate)
  "Compare a detached observation with EVALUATE's result at a fixed pose.
This does not resimulate or change either game state or selected tick."
  (let ((source (field (sample run tick) "observation")))
    (object "mode" "fixed-pose" "run" (run-id run) "tick" tick "source" source
            "candidate" (funcall evaluate (copy-value source)))))
