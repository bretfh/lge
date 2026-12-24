(require :asdf)
(asdf:load-system :lisp-graphics/browser)

(defpackage #:lisp-graphics/test/registry
  (:use #:cl)
  (:local-nicknames (#:d #:lisp-graphics/data)
                    (#:fault #:lisp-graphics/run/fault)
                    (#:registry #:lisp-graphics/gl/registry)
                    (#:layout #:lisp-graphics/gl/layout)
                    (#:program #:lisp-graphics/gl/program)
                    (#:mesh #:lisp-graphics/gl/mesh)
                    (#:target #:lisp-graphics/gl/target)
                    (#:picture #:lisp-graphics/gl/texture)
                    (#:pass #:lisp-graphics/gl/pass)))
(in-package #:lisp-graphics/test/registry)

(defvar *checks* 0)
(defvar *failures* 0)

(defun fail (fmt &rest args)
  (incf *failures*)
  (format *error-output* "~&FAIL  ~?~%" fmt args))

(defmacro check (name form)
  `(progn (incf *checks*)
          (handler-case (unless ,form (fail "~a" ,name))
            (error (e) (fail "~a~%      ~a" ,name e)))))

(defmacro refused (&body body)
  "Whether BODY signalled. A declaration that must not register is not tested by
its answer: a registering function answers a name and FORGET answers NIL, so
IGNORE-ERRORS cannot tell a refusal from a success."
  `(handler-case (progn ,@body nil)
     (error () t)))

(defun octets (n &optional (from 0))
  (let ((v (make-array n :element-type '(unsigned-byte 8))))
    (dotimes (i n v) (setf (aref v i) (mod (+ i from) 256)))))

(defun heard (thunk &optional (as :reg-probe))
  "Every (kind . name) a listener hears while THUNK runs, in order.

Registered and unwatched around the one form, so what comes back is what that
form caused and not what the file has declared since it started."
  (let ((log (d:box '())))
    (registry:watch as
                    (lambda (kind name)
                      (d:swap! log (lambda (all) (cons (cons kind name) all)))))
    (unwind-protect (funcall thunk)
      (registry:unwatch as))
    (reverse (d:held log))))

(layout:deflayout "reg-vertex" (pos 3 :f32))

(program:defprogram "reg-program"
  :vertex "void main() { gl_Position = vec4(0.0, 0.0, 0.0, 1.0); }"
  :fragment "out vec4 frag; void main() { frag = vec4(1.0); }")

(target:deftarget "reg-target" :width 64 :height 64)

(defparameter +tri-verts+ (octets 36 3))
(defparameter +tri-indices+ #(0 1 2))
(defparameter +tri-bounds+ #(-1.0 -1.0 -1.0 1.0 1.0 1.0))

(defun declare-mesh (&optional (name "reg-mesh"))
  (mesh:mesh name :layout "reg-vertex" :verts +tri-verts+
                  :indices +tri-indices+ :bounds +tri-bounds+))

(defun declare-texture (&optional (name "reg-texture"))
  (picture:texture name :width 2 :height 2 :levels (list (octets 16))
                        :min-filter :nearest))

(defun declare-pass (&optional (name "reg-pass"))
  (pass:pass name :program "reg-program" :target "reg-target"))

(check "declaring a layout says so"
       (equal '((:layout . "reg-late")) (heard (lambda () (layout:deflayout "reg-late" (pos 3 :f32))))))

(check "declaring a program says so"
       (equal '((:program . "reg-second"))
              (heard (lambda () (program:program "reg-second" :vertex "" :fragment "")))))

(check "declaring a mesh says so"
       (equal '((:mesh . "reg-mesh")) (heard #'declare-mesh)))

(check "declaring a target says so"
       (equal '((:target . "reg-spare"))
              (heard (lambda () (target:target "reg-spare" :width 8 :height 8)))))

(check "declaring a texture says so"
       (equal '((:texture . "reg-texture")) (heard #'declare-texture)))

(check "declaring a pass says so"
       (equal '((:pass . "reg-pass")) (heard #'declare-pass)))

(check "redeclaring says so again, with the same kind and name"
       (equal '((:mesh . "reg-mesh") (:mesh . "reg-mesh"))
              (heard (lambda () (declare-mesh) (declare-mesh)))))

(check "forgetting a layout says so"
       (equal '((:layout . "reg-late")) (heard (lambda () (layout:forget "reg-late")))))

(check "forgetting a program says so"
       (equal '((:program . "reg-second")) (heard (lambda () (program:forget "reg-second")))))

(check "forgetting a mesh says so"
       (equal '((:mesh . "reg-gone"))
              (progn (declare-mesh "reg-gone")
                     (heard (lambda () (mesh:forget "reg-gone"))))))

(check "forgetting a target says so"
       (equal '((:target . "reg-spare")) (heard (lambda () (target:forget "reg-spare")))))

(check "forgetting a texture says so"
       (equal '((:texture . "reg-gone"))
              (progn (declare-texture "reg-gone")
                     (heard (lambda () (picture:forget "reg-gone"))))))

(check "forgetting a pass says so"
       (equal '((:pass . "reg-gone"))
              (progn (declare-pass "reg-gone")
                     (heard (lambda () (pass:forget "reg-gone"))))))

(check "a forget is heard as a declaration is, and NAMED is what tells them apart"
       (let ((state '()))
         (registry:watch :reg-state
                         (lambda (kind name)
                           (push (list kind name (and (mesh:named name) t)) state)))
         (unwind-protect (progn (declare-mesh "reg-pair") (mesh:forget "reg-pair"))
           (registry:unwatch :reg-state))
         (equal '((:mesh "reg-pair" nil) (:mesh "reg-pair" t)) state)))

(check "the listener sees the new value and not the one it replaced"
       (let ((strides '()))
         (layout:layout "reg-moving" '(pos 3 :f32))
         (registry:watch :reg-stride
                         (lambda (kind name)
                           (declare (ignore kind))
                           (push (layout:stride (layout:named name)) strides)))
         (unwind-protect (layout:layout "reg-moving" '(pos 3 :f32) '(uv 2 :f32))
           (registry:unwatch :reg-stride))
         (equal '(20) strides)))

(check "two listeners both hear one change"
       (let ((one nil) (two nil))
         (registry:watch :reg-one (lambda (kind name) (setf one (cons kind name))))
         (registry:watch :reg-two (lambda (kind name) (setf two (cons kind name))))
         (unwind-protect (declare-texture)
           (registry:unwatch :reg-one)
           (registry:unwatch :reg-two))
         (and (equal '(:texture . "reg-texture") one)
              (equal '(:texture . "reg-texture") two))))

(check "registering twice under one name replaces rather than doubles"
       (let ((n 0))
         (registry:watch :reg-twice (lambda (kind name) (declare (ignore kind name)) (incf n)))
         (registry:watch :reg-twice (lambda (kind name) (declare (ignore kind name)) (incf n 10)))
         (unwind-protect (declare-mesh)
           (registry:unwatch :reg-twice))
         (= 10 n)))

(check "a listener that throws does not stop the ones either side of it"
       (let ((heard '()))
         (fault:forget-faults)
         (registry:watch :reg-first-throws
                         (lambda (kind name) (declare (ignore kind name))
                           (error "a deliberate listener")))
         (registry:watch :reg-survives (lambda (kind name) (push (cons kind name) heard)))
         (registry:watch :reg-last-throws
                         (lambda (kind name) (declare (ignore kind name))
                           (error "a deliberate listener")))
         (unwind-protect (declare-mesh)
           (registry:unwatch :reg-first-throws)
           (registry:unwatch :reg-survives)
           (registry:unwatch :reg-last-throws))
         (equal '((:mesh . "reg-mesh")) heard)))

(check "what a listener threw is kept, under that listener's own name"
       (let ((kept (fault:faults)))
         (and (find "a deliberate listener" kept
                    :key (lambda (f) (princ-to-string (fault:condition-of f)))
                    :test #'string=)
              (find :reg-first-throws kept :key #'fault:label)
              (find :reg-last-throws kept :key #'fault:label))))

(check "a listener that throws does not stop the registration"
       (progn (fault:forget-faults)
              (registry:watch :reg-throws
                              (lambda (kind name) (declare (ignore kind name))
                                (error "a deliberate listener")))
              (unwind-protect (declare-mesh "reg-anyway")
                (registry:unwatch :reg-throws))
              (and (mesh:named "reg-anyway") t)))

(fault:forget-faults)

(check "unwatch stops the one it names and leaves the other"
       (let ((gone '()) (kept '()))
         (registry:watch :reg-gone (lambda (kind name) (push (cons kind name) gone)))
         (registry:watch :reg-kept (lambda (kind name) (push (cons kind name) kept)))
         (unwind-protect
              (progn (declare-mesh)
                     (registry:unwatch :reg-gone)
                     (declare-mesh))
           (registry:unwatch :reg-gone)
           (registry:unwatch :reg-kept))
         (and (= 1 (length gone)) (= 2 (length kept)))))

(check "unwatching a name nobody registered is no error"
       (null (registry:unwatch :reg-never-was)))

(check "the listeners are the ones registered and no others"
       (let ((before (d:size (registry:listeners))))
         (registry:watch :reg-counted (lambda (kind name) (declare (ignore kind name))))
         (let ((during (registry:listeners)))
           (registry:unwatch :reg-counted)
           (and (= (1+ before) (d:size during))
                (d:at during :reg-counted)
                (= before (d:size (registry:listeners)))))))

(check "a layout that is refused says nothing"
       (let ((quiet (heard (lambda () (refused (layout:layout "reg-bad" '(a 1 :f64)))))))
         (and (null quiet) (null (layout:named "reg-bad")))))

(check "a mesh that is refused says nothing"
       (let ((quiet (heard (lambda ()
                             (refused (mesh:mesh "reg-bad" :layout "reg-vertex"
                                                 :verts (octets 37)
                                                 :indices +tri-indices+
                                                 :bounds +tri-bounds+))))))
         (and (null quiet) (null (mesh:named "reg-bad")))))

(check "a texture that is refused says nothing"
       (let ((quiet (heard (lambda ()
                             (refused (picture:texture "reg-bad" :width 2 :height 2
                                                       :levels (list (octets 15))
                                                       :min-filter :nearest))))))
         (and (null quiet) (null (picture:named "reg-bad")))))

(check "a target that is refused says nothing"
       (let ((quiet (heard (lambda () (refused (target:target "reg-bad" :colour :rgba9))))))
         (and (null quiet) (null (target:named "reg-bad")))))

(check "a pass that is refused says nothing"
       (let ((quiet (heard (lambda ()
                             (refused (pass:pass "reg-bad" :program "nonesuch"
                                                 :target "screen"))))))
         (and (null quiet) (null (pass:named "reg-bad")))))

(check "a forget that is refused says nothing"
       (let ((quiet (heard (lambda () (refused (target:forget target:+screen+))))))
         (and (null quiet) (target:named target:+screen+) t)))

(format t "~&~d checks, ~d failures~%" *checks* *failures*)
(sb-ext:exit :code (if (plusp *failures*) 1 0))
