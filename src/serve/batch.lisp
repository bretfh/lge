(defpackage #:lisp-graphics/serve/batch
  (:use #:cl)
  (:local-nicknames (#:sock #:lisp-graphics/serve/socket) (#:echo #:lisp-graphics/serve/echo)
                    (#:blob #:lisp-graphics/wire/blob) (#:jzon #:com.inuoe.jzon)
                    (#:meter #:lisp-graphics/serve/meter) (#:pool #:lisp-graphics/run/pool))
  (:documentation "A client's frames for one tick as one binary message.")
  (:export #:send-batch #:send-batches #:flush-pending #:stop-encoders #:*encoders* #:*on* #:gather #:*stamp* #:clock #:with-shared-frames))
(in-package #:lisp-graphics/serve/batch)

(defvar *on* t)
(defvar *stamp* nil)

(defun clock ()
  (/ (coerce (get-internal-real-time) 'double-float) internal-time-units-per-second))
(defvar *held* (make-hash-table :test 'equal))
(defvar *queued* (make-hash-table :test 'equal))
(defparameter +key+ "lisp-graphics/batch")
(defvar *lock* (bordeaux-threads:make-lock "batch"))

(defmethod sock:release-client-state :after ((id string))
  "Release the last snapshot even if there is no subsequent batch."
  (bordeaux-threads:with-lock-held (*lock*)
    (remhash id *held*)
    (remhash id *queued*)))

(defun gather (id key frame &optional force forget-echo)
  "Defer echo retirement until encoding because a declaration can still
replace a queued removal before the next tick."
  (bordeaux-threads:with-lock-held (*lock*)
    (multiple-value-bind (held batching) (gethash id *held*)
      (when (and batching *on* key)
        (setf (gethash id *held*)
              (cons (list key frame force forget-echo) (remove key held :key #'first :test #'equal)))
        t))))

(defun %take (id)
  (bordeaux-threads:with-lock-held (*lock*)
    (when (> (hash-table-count *held*) (length (sock:ids)))
      (dolist (table (list *held* *queued*))
        (maphash (lambda (k v) (declare (ignore v)) (unless (member k (sock:ids) :test #'equal) (remhash k table)))
                 table)))
    (prog1 (reverse (gethash id *held*))
      (setf (gethash id *held*) '()))))

(defvar *shared-shapes* nil)
(defmacro with-shared-frames ((pairs) &body body)
  "Share encodings for PAIRS within this dynamic scope. Their reachable
payloads must stay read-only through delivery. Mutable frames bypass the
cache and no client or tick history survives this call."
 `(let ((*shared-shapes* (make-hash-table :test 'eq)))
   (dolist (pair ,pairs)
    (let ((frame (cdr pair)))
     (when (and (hash-table-p frame) (not (gethash frame *shared-shapes*)))
      (setf (gethash frame *shared-shapes*) (multiple-value-list (%encode-shape frame))))))
   ,@body))
(defun %shape (frame)
 (let ((shared (and *shared-shapes* (gethash frame *shared-shapes*))))
  (if shared (values-list shared) (%encode-shape frame))))
(defun %encode-shape (frame)
  (let ((blob:*placing* (make-array 4 :adjustable t :fill-pointer 0)))
    (values (jzon:stringify frame)
            (map 'list #'blob:raw-octets blob:*placing*))))

(defun %pad (n) (logand (+ n 3) (lognot 3)))

(defun %assemble (parts)
  "Pack one self-contained message, storing byte-identical blobs only once.

Offsets are already explicit in the batch header. Sharing ranges changes neither
frame order nor the schema, and the client's expander copies each range before
handing it to rendering/interpolation. Compare octets, not float values or object
identity: distinct equipment frames may contain equal independently packed rows.
The table lives for this call only; no earlier tick, recipient or queued message
is required to decode the result. Input blobs must stay read-only during assembly,
as they must for the ordinary header/write path. OUT owns its copied bytes.
The second value attributes each unique blob to its first frame, plus that
frame's UTF-8 shape bytes. Header bookkeeping and padding remain batch overhead.
Group blobs by length and bound comparisons within each bucket."
  (let* ((at 0)
         (offsets (make-hash-table :test 'eql))
         (chunks nil)
         (charges nil)
         (header
           (with-output-to-string (out)
             (write-char #\[ out)
             (format out "~,4f" (or *stamp* (clock)))
             (loop :for (key shape octets) :in parts
                   :for charged := (if meter:*on*
                                       (length (sb-ext:string-to-octets shape :external-format :utf-8))
                                       0)
                   :do (write-char #\, out)
                       (write-string "{\"k\":" out)
                       (write-string (jzon:stringify key) out)
                       (write-string ",\"b\":[" out)
                       (loop :for o :in octets
                             :for first-blob := t :then nil
                             :do (unless first-blob (write-char #\, out))
                                 (let* ((size (length o))
                                        (bucket (gethash size offsets))
                                        (found (if (hash-table-p bucket)
                                                   (gethash o bucket)
                                                   (find o bucket :key #'cdr :test #'equalp)))
                                        (offset (if found (car found) at)))
                                   (unless found
                                     (incf charged size)
                                     (let ((chunk (cons at o)))
                                       (if (hash-table-p bucket)
                                           (setf (gethash o bucket) chunk)
                                           (progn
                                             (push chunk bucket)
                                             (when (> (length bucket) 8)
                                               (let ((table (make-hash-table :test 'equalp)))
                                                 (dolist (item bucket)
                                                   (setf (gethash (cdr item) table) item))
                                                 (setf bucket table)))
                                             (setf (gethash size offsets) bucket)))
                                       (push chunk chunks))
                                     (setf at (%pad (+ at size))))
                                   (format out "~d,~d" offset size)))
                       (write-string "],\"f\":" out)
                       (write-string shape out)
                       (write-char #\} out)
                       (when meter:*on*
                         (push (cons (meter:kind-of shape) charged) charges)))
             (write-char #\] out)))
         (head (sb-ext:string-to-octets header :external-format :utf-8))
         (base (%pad (+ 4 (length head))))
         (out (make-array (+ base at) :element-type '(unsigned-byte 8) :initial-element 0)))
    (setf (aref out 0) (ldb (byte 8 0) (length head))
          (aref out 1) (ldb (byte 8 8) (length head))
          (aref out 2) (ldb (byte 8 16) (length head))
          (aref out 3) (ldb (byte 8 24) (length head)))
    (replace out head :start1 4)
    (dolist (chunk chunks)
      (replace out (cdr chunk) :start1 (+ base (car chunk))))
    (values out (nreverse charges))))

(defun send-batch (id pairs &key (server sock:*server*) force)
  (lisp-graphics/run/trace:span ("send-batch")
    (%send-batch id pairs server force)))

(defun flush-pending ()
  "Finish a presentation even when no draw or uniform values changed.
Snapshot pending IDs under the lock. SEND-BATCH takes that lock itself."
  (let ((ids (bordeaux-threads:with-lock-held (*lock*)
               (loop for id being the hash-keys of *held* using (hash-value pending)
                     when pending collect id))))
    (dolist (id ids)
      (when (sock:drawing-p id) (send-batch id nil)))))

(defun %send-batch (id pairs server force)
  (let ((parts '()))
    (loop :for (key frame forced forget-echo) :in (append (%take id)
                                             (loop :for (key . frame) :in pairs :collect (list key frame force)))
          :do (if (and *on* key (hash-table-p frame))
                  (multiple-value-bind (shape octets) (%shape frame)
                    (when (echo:sendp id key (cons shape octets) forced)
                      (push (list key shape octets) parts)))
                  (sock:send-to id frame :key key :server server :force forced))
              (when forget-echo (echo:forget-key id key)))
    (when parts
      (let ((parts (%merge id (nreverse parts) server)))
        (multiple-value-bind (message charges)
            (lisp-graphics/run/trace:span ("assemble") (%assemble parts))
          (let ((meter:*parts* charges))
            (sock:write-to id message server +key+)))))))

(defun %merge (id parts server)
  (bordeaux-threads:with-lock-held (*lock*)
    (let* ((old (and (sock:queued-p id +key+ server) (gethash id *queued*)))
           (all (append (remove-if (lambda (p) (find (first p) parts :key #'first :test #'equal)) old)
                        parts)))
      (setf (gethash id *queued*) all))))

(defvar *encoders* nil)
(defvar *encoders-lock* (bordeaux-threads:make-lock "encoders"))

(defun %encoders ()
  (or *encoders*
      (bordeaux-threads:with-lock-held (*encoders-lock*)
        (or *encoders* (setf *encoders* (pool:make-pool))))))

(defun stop-encoders ()
  (bordeaux-threads:with-lock-held (*encoders-lock*)
    (pool:stop-pool *encoders*)
    (setf *encoders* nil)))

(defun send-batches (sends &key (server sock:*server*))
  (let* ((shapes *shared-shapes*) (stamp (or *stamp* (clock)))
         (pool (and (cdr sends) (%encoders)))
         (chunks (if pool (* 4 (1+ (pool:pool-size pool))) 1))
         (size (max 1 (ceiling (length sends) chunks))))
    (pool:run-jobs
     (loop for tail on sends by (lambda (l) (nthcdr size l))
           collect (let ((chunk (subseq tail 0 (min size (length tail)))))
                     (lambda ()
                       (let ((*shared-shapes* shapes) (*stamp* stamp))
                         (loop for (id . pairs) in chunk do (send-batch id pairs :server server))))))
     pool)))
