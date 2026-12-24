(require :asdf)
(asdf:load-system :lisp-graphics/browser)

(defpackage #:lisp-graphics/test/fixes
  (:use #:cl)
  (:local-nicknames (#:d #:lisp-graphics/data)
                    (#:blob #:lisp-graphics/wire/blob)
                    (#:fault #:lisp-graphics/run/fault)
                    (#:shader #:lisp-graphics/gl/shader)))
(in-package #:lisp-graphics/test/fixes)

(defvar *checks* 0)
(defvar *failures* 0)

(defun fail (fmt &rest args)
  (incf *failures*)
  (format *error-output* "~&FAIL  ~?~%" fmt args))

(defmacro check (name form)
  `(progn (incf *checks*)
          (handler-case (unless ,form (fail "~a" ,name))
            (error (e) (fail "~a~%      ~a" ,name e)))))

(defun root ()
  (asdf:system-source-directory :lisp-graphics))

(defun file-text (path)
  (with-open-file (in path :element-type 'character)
    (let ((out (make-string (file-length in))))
      (subseq out 0 (read-sequence out in)))))

(defparameter +decoder-js+
  "const b=atob(s),n=b.length,a=new Uint8Array(n);for(let i=0;i<n;i++)a[i]=b.charCodeAt(i);return a;"
  "The decode loop src/wire/frame.lisp ships to the browser.

Held here as text and matched against the source, because %BYTES lives inside
#+JSCL-TARGET and does not exist in this image at all. Testing a paraphrase of
the loop would prove nothing about the loop that runs.")

(defvar *node-error* nil
  "Whatever node last said on its error stream. A check that fails because node
is not there and a check that fails because the bytes were wrong have nothing to
do with each other, and the message has to be able to tell them apart.")

(defun node-octets (base64)
  "The octets +DECODER-JS+ makes of BASE64, run by node the way the browser runs
it: through the Function constructor, not through a rewrite of the loop in some
other language. :FAILED when node did not run, which is not the same answer as
no octets.

A template literal holds the body, so nothing in it has to be escaped: the body
contains no backtick and no backslash, and the base64 alphabet is safe inside a
JS string."
  (let ((script (merge-pathnames "lisp-graphics-fixes-decoder.js"
                                 (uiop:temporary-directory))))
    (unwind-protect
         (progn
           (with-open-file (out script :direction :output :if-exists :supersede)
             (format out "const body = `~a`;~%" +decoder-js+)
             (format out "const f = new Function(\"s\", body);~%")
             (format out "process.stdout.write(Array.from(f(\"~a\")).join(\",\"));~%"
                     base64))
           (multiple-value-bind (out err code)
               (uiop:run-program (list "node" (namestring script))
                                 :output :string :error-output :string
                                 :ignore-error-status t)
             (setf *node-error* (and (not (zerop code))
                                     (or err "node did not run at all")))
             (cond ((not (zerop code)) :failed)
                   ((string= "" out) '())
                   (t (loop :for start := 0 :then (1+ comma)
                            :for comma := (position #\, out :start start)
                            :collect (parse-integer out :start start :end comma)
                            :while comma)))))
      (ignore-errors (delete-file script)))))

(check "the decoder in frame.lisp is the one this file tests"
       (let ((text (file-text (merge-pathnames "src/wire/frame.lisp" (root)))))
         (or (search +decoder-js+ text)
             (fail "src/wire/frame.lisp no longer contains the decode loop this ~
                    file holds. The source moved and the test did not."))))

(check "node decodes a known base64 string to the right octets"
       (let ((got (node-octets "TWFu")))
         (or (equal '(77 97 110) got)
             (fail "the decode loop answered ~s and not (77 97 110)~@[. node ~
                    said: ~a~]" got *node-error*))))

(check "the decode loop takes back what u8-blob sent"
       (equal '(0 1 2 253 254 255)
              (node-octets
               (blob:u8-blob (make-array 6 :element-type '(unsigned-byte 8)
                                           :initial-contents
                                           '(0 1 2 253 254 255))))))

(check "the decode loop takes back what f32-blob sent"
       (equal '(0 0 128 63) (node-octets (blob:f32-blob #(1.0)))))

(check "an empty blob decodes to no octets rather than to a failure"
       (equal '() (node-octets "")))

(shader:define-shader-entity fixes-base () ())
(shader:define-class-shader (fixes-base :fragment)
  "vec3 base(vec3 c) { return c; }")

(defun bump (text)
  "Redefine FIXES-BASE's fragment, which is what a live shader edit is."
  (shader:define-class-shader (fixes-base :fragment) text))

(check "two listeners under different names both hear a change"
       (let ((a '()) (b '()))
         (shader:watch :fixes-a (lambda (n) (push n a)))
         (shader:watch :fixes-b (lambda (n) (push n b)))
         (unwind-protect
              (progn (bump "vec3 base(vec3 c) { return c * 2.0; }")
                     (and (member 'fixes-base a) (member 'fixes-base b)))
           (shader:unwatch :fixes-a)
           (shader:unwatch :fixes-b))))

(check "a listener that throws does not stop the ones either side of it"
       (let ((heard '()))
         (fault:forget-faults)
         (shader:watch :fixes-1-throws
                       (lambda (n) (declare (ignore n))
                         (error "a deliberate listener")))
         (shader:watch :fixes-2-survives (lambda (n) (push n heard)))
         (shader:watch :fixes-3-throws
                       (lambda (n) (declare (ignore n))
                         (error "a deliberate listener")))
         (unwind-protect
              (progn (bump "vec3 base(vec3 c) { return c * 3.0; }")
                     (member 'fixes-base heard))
           (shader:unwatch :fixes-1-throws)
           (shader:unwatch :fixes-2-survives)
           (shader:unwatch :fixes-3-throws))))

(check "what the listener threw is kept rather than swallowed"
       (find "a deliberate listener" (fault:faults)
             :key (lambda (f) (princ-to-string (fault:condition-of f)))
             :test #'string=))

(check "unwatch takes one listener off and leaves the other"
       (let ((gone '()) (stayed '()))
         (shader:watch :fixes-gone (lambda (n) (push n gone)))
         (shader:watch :fixes-stayed (lambda (n) (push n stayed)))
         (shader:unwatch :fixes-gone)
         (unwind-protect
              (progn (bump "vec3 base(vec3 c) { return c * 4.0; }")
                     (and (null gone) (member 'fixes-base stayed)))
           (shader:unwatch :fixes-stayed))))

(check "watching twice under one name replaces rather than doubles"
       (let ((n 0))
         (shader:watch :fixes-once (lambda (name) (declare (ignore name)) (incf n)))
         (shader:watch :fixes-once (lambda (name) (declare (ignore name)) (incf n)))
         (unwind-protect
              (progn (bump "vec3 base(vec3 c) { return c * 5.0; }")
                     (= 1 n))
           (shader:unwatch :fixes-once))))

(check "a binding scoped to one form fires alongside the registry"
       (let ((bound '()) (named '()))
         (shader:watch :fixes-named (lambda (n) (push n named)))
         (unwind-protect
              (progn
                (let ((shader:*on-change* (lambda (n) (push n bound))))
                  (bump "vec3 base(vec3 c) { return c * 6.0; }"))
                (and (member 'fixes-base bound) (member 'fixes-base named)))
           (shader:unwatch :fixes-named))))

(check "the registry is empty again once every listener has been taken off"
       (d:emptyp (d:all shader::*listeners*)))

(fault:forget-faults)

(defparameter +boids+ 25000
  "What flock encodes a tick, which is the size the encoder was measured at.")

(defparameter +buffer-octets+ (* 4 +boids+)
  "What a scratch buffer for that many floats costs. The allocation check is
looking for the absence of exactly this number, which is why it is written down
rather than folded into a ceiling.")

(defun boid-floats (value)
  (make-array +boids+ :element-type 'single-float :initial-element value))

(defun octets-a-call (values)
  "What one F32-BLOB of VALUES costs, averaged over ten, after a full GC.

Measured here rather than assumed. The figure this file was written against is
133360 octets a call, against a base64 string of 133336 base-chars: the string,
its header, and nothing else."
  (blob:f32-blob values)
  (sb-ext:gc :full t)
  (let ((before (sb-ext:get-bytes-consed)))
    (dotimes (i 10) (blob:f32-blob values))
    (round (- (sb-ext:get-bytes-consed) before) 10)))

(check "an f32 blob allocates its string and not a fresh scratch buffer"
       (let* ((v (boid-floats 1.5))
              (string-octets (length (blob:f32-blob v)))
              (each (octets-a-call v)))
         (or (< each (+ string-octets +buffer-octets+))
             (fail "an f32 blob of ~d floats consed ~d octets a call, against a ~
                    base64 string of ~d and a scratch buffer of ~d. That is a ~
                    buffer a call."
                   +boids+ each string-octets +buffer-octets+))))

(check "and the difference is a string header rather than anything else"
       (let* ((v (boid-floats 1.5))
              (string-octets (length (blob:f32-blob v))))
         (< (- (octets-a-call v) string-octets) 256)))

(check "threads encoding at once do not tread on each other"
       (let* ((vectors (loop :for k :below 4
                             :collect (boid-floats (float (+ 2 k) 1.0))))
              (want (mapcar #'blob:f32-blob vectors))
              (threads (loop :for v :in vectors
                             :for w :in want
                             :collect (sb-thread:make-thread
                                       (lambda (values answer)
                                         (loop :repeat 50
                                               :always
                                               (string= answer
                                                        (blob:f32-blob values))))
                                       :arguments (list v w)
                                       :name "a fixes encoder"))))
         (every #'identity (mapcar #'sb-thread:join-thread threads))))

(check "an octet vector still goes out without touching the pool"
       (string= "AAEC/f7/"
                (blob:u8-blob (make-array 6 :element-type '(unsigned-byte 8)
                                            :initial-contents
                                            '(0 1 2 253 254 255)))))

(check "a blob whose writer throws gives its buffer back"
       (progn
         (dotimes (i blob::+buffers+) (setf (svref blob::*pool* i) nil))
         (handler-case
             (blob::%blob (boid-floats 1.5) 4
                          (lambda (x) (declare (ignore x))
                            (error "a deliberate writer")))
           (error () nil))
         (and (find-if-not #'null blob::*pool*) t)))

(check "opticl is a dependency this image actually has"
       (and (find-package "OPTICL") t))

(format t "~&~d checks, ~d failures~%" *checks* *failures*)
(sb-ext:exit :code (if (plusp *failures*) 1 0))
