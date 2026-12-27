(defpackage #:lisp-graphics/implementation
  (:use #:cl)
  (:documentation "Implementation services used by the same application on SBCL and Miser.")
  (:import-from #+sbcl #:sb-thread #+miser #:miser-thread
                #:make-mutex #:with-mutex #:holding-mutex-p #:make-thread #:join-thread
                #:make-semaphore #:signal-semaphore #:wait-on-semaphore
                #:*current-thread* #:interrupt-thread #:list-all-threads #:thread-name #:thread-alive-p)
  (:import-from #+sbcl #:sb-ext #+miser #:miser-thread #:with-timeout #:timeout)
  (:import-from #+sbcl #:sb-ext #+miser #:miser-ext #:get-bytes-consed #:make-weak-pointer #:weak-pointer-value #:package-local-nicknames)
  (:import-from #+sbcl #:sb-ext #+miser #:miser-thread #:compare-and-swap #:atomic-incf)
  (:import-from #+sbcl #:sb-ext #+miser #:miser-ext #:float-nan-p #:float-infinity-p)
  (:import-from #+sbcl #:sb-kernel #+miser #:miser-ext #:make-single-float #:single-float-bits)
  (:import-from #+sbcl #:sb-int #+miser #:miser-ext #:with-float-traps-masked)
  (:export #:make-mutex #:with-mutex #:make-thread #:join-thread #:with-recursive-lock
           #:make-semaphore #:signal-semaphore #:wait-on-semaphore #:compare-and-swap #:atomic-incf
           #:float-nan-p #:float-infinity-p #:make-single-float #:single-float-bits #:with-float-traps-masked
           #:*current-thread* #:interrupt-thread #:list-all-threads #:thread-name #:thread-alive-p #:with-timeout #:timeout
           #:get-bytes-consed #:make-weak-pointer #:weak-pointer-value #:package-local-nicknames
           #:seeded-state #:global-value #:running-functions))
(in-package #:lisp-graphics/implementation)

(defmacro with-recursive-lock ((lock) &body body)
  "Allow nested presentation on the thread that already owns LOCK."
  (let ((mutex (gensym)) (run (gensym)))
    `(let ((,mutex ,lock))
       (flet ((,run () ,@body))
         (if (holding-mutex-p ,mutex) (,run) (with-mutex (,mutex) (,run)))))))

(defun seeded-state (seed)
  "Start a replay stream for this implementation. Miser exposes copying and clock seeding.
Its four-word generator needs a nonzero state. Fold the full seed into that range."
  #+sbcl (sb-ext:seed-random-state seed)
  #+miser
  (let* ((seed (1+ (mod seed (1- (ash 1 128)))))
         (state (miser-internal/numbers/random::%make-state
                :a (ldb (byte 32 0) seed) :b (ldb (byte 32 32) seed)
                :c (ldb (byte 32 64) seed) :d (ldb (byte 32 96) seed))))
    (dotimes (i 16 state) (random 65536 state))))

(defun running-functions (count)
  "The names of the COUNT innermost functions on the stack. One without a name is (:AT file position) when that is known."
  #+sbcl
  (let ((names nil))
    (sb-debug:map-backtrace (lambda (frame) (push (sb-di:debug-fun-name (sb-di:frame-debug-fun frame)) names)) :count count)
    (nreverse names))
  #+miser
  (miser-debug:call-with-debugging-environment
   (lambda ()
     (loop for frame in (miser-debug:compute-backtrace 0 count)
           collect (or (miser-debug:frame-name frame)
                       (multiple-value-bind (file position) (ignore-errors (miser-debug:frame-source-location frame))
                         (when file (list :at (file-namestring file) position))))))))

(defun global-value (symbol)
  "Read a publisher installed outside the current application."
  #+sbcl (sb-ext:symbol-global-value symbol)
  #+miser (symbol-value symbol))
