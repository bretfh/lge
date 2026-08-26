(require :asdf)
(asdf:load-system :flock)

(defpackage #:lge2/test/live
  (:use #:cl)
  (:local-nicknames (#:d #:lge2/data)
                    (#:frame #:lge2/wire/frame)
                    (#:fault #:lge2/run/fault)
                    (#:program #:lge2/gl/program)
                    (#:shader #:lge2/gl/shader)
                    (#:sock #:lge2/serve/socket)
                    (#:jzon #:com.inuoe.jzon)
                    (#:wsd #:websocket-driver)))
(in-package #:lge2/test/live)

(defvar *checks* 0)
(defvar *failures* 0)
(defparameter +port+ (+ 8300 (random 900)))

(defun fail (fmt &rest args)
  (incf *failures*)
  (format *error-output* "~&FAIL  ~?~%" fmt args))

(defmacro check (name form)
  `(progn (incf *checks*)
          (handler-case (unless ,form (fail "~a" ,name))
            (error (e) (fail "~a~%      ~a" ,name e)))))

(defun report-and-exit ()
  (format t "~&~d checks, ~d failures~%" *checks* *failures*)
  (sb-ext:exit :code (if (plusp *failures*) 1 0)))

(defun watching ()
  "A client that keeps every fragment shader it is ever sent, newest first."
  (let ((seen (d:box '()))
        (client (wsd:make-client (format nil "ws://localhost:~a/" +port+))))
    (wsd:on :message client
            (lambda (text)
              (fault:attempt
               (lambda ()
                 (let* ((parsed (jzon:parse text))
                        (type (frame:frame-type parsed)))
                   (when (string= "welcome" type)
                     (wsd:send client
                               (jzon:stringify
                                (frame:build "hello" :schema (frame:schema-hash)))))
                   (when (string= "shaders" type)
                     (let ((programs (frame:read-of "shaders" "programs" parsed)))
                       (when (plusp (length programs))
                         (d:swap! seen
                                  (lambda (all)
                                    (cons (gethash "fragment" (aref programs 0))
                                          all))))))))
               "a frame the harness was reading")))
    (wsd:start-connection client)
    (values seen client)))

(flock:start :port +port+ :count 40)
(sleep 0.6)

(unwind-protect
     (progn

(check "a shader entity composes through its precedence list"
       (let ((text (program:fragment (program:named "boid"))))
         (and (search "vec3 tint" text)
              (search "void main" text)
              (< (search "vec3 tint" text) (search "void main" text)))))

(check "the version line goes on once, and first"
       (let ((text (program:fragment (program:named "boid"))))
         (and (zerop (search "#version 300 es" text))
              (null (search "#version" text :start2 15)))))

(check "redefining a mixin reaches a client that is already connected"
       (multiple-value-bind (seen client) (watching)
         (sleep 1.0)
         (let ((before (first (d:held seen))))
           (shader:define-class-shader (flock:tinted :fragment 10)
             "vec3 tint(vec3 c) { return c.bgr; }")
           (sleep 1.0)
           (let ((after (first (d:held seen))))
             (handler-case (wsd:close-connection client) (error () nil))
             (and before after
                  (search "return c;" before)
                  (search "c.bgr" after))))))

(check "and it is the class it was mixed into that moved"
       (search "c.bgr" (program:fragment (program:named "boid"))))

(check "putting the mixin back puts the program back"
       (progn
         (shader:define-class-shader (flock:tinted :fragment 10)
           "vec3 tint(vec3 c) { return c; }")
         (and (search "return c;" (program:fragment (program:named "boid")))
              (null (search "c.bgr" (program:fragment (program:named "boid")))))))

       nil)
  (flock:stop))

(report-and-exit)
