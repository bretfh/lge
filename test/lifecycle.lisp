(require :asdf)
(asdf:load-system :lisp-graphics/browser)

(defpackage #:lisp-graphics/test/lifecycle
  (:use #:cl)
  (:local-nicknames (#:d #:lisp-graphics/data)
                    (#:fault #:lisp-graphics/run/fault)
                    (#:actors #:lisp-graphics/run/actors)
                    (#:sock #:lisp-graphics/serve/socket)
                    (#:registry #:lisp-graphics/gl/registry)
                    (#:layout #:lisp-graphics/gl/layout)
                    (#:target #:lisp-graphics/gl/target)
                    (#:pass #:lisp-graphics/gl/pass)
                    (#:program #:lisp-graphics/gl/program)
                    (#:game #:lisp-graphics/game/protocol)
                    (#:knob #:lisp-graphics/game/knob)
                    (#:serve #:lisp-graphics/game/serve)))
(in-package #:lisp-graphics/test/lifecycle)

(defvar *checks* 0)
(defvar *failures* 0)

(defun fail (fmt &rest args)
  (incf *failures*)
  (format *error-output* "~&FAIL  ~?~%" fmt args))

(defmacro check (name form)
  `(progn (incf *checks*)
          (handler-case (unless ,form (fail "~a" ,name))
            (error (e) (fail "~a~%      ~a" ,name e)))))

(defparameter +port+ 8531
  "Nobody else's. The agents working beside this one were given other ranges.")

(defvar *ticks* 0)
(defvar *torn* 0)
(defvar *greeted* '())

(defclass probe (game:game) ()
  (:default-initargs :name "probe" :port +port+ :rate 60 :check-client nil))

(defmethod game:setup ((g probe))
  (program:program "probe" :vertex "void main(){}" :fragment "void main(){}"
                           :uniforms '())
  (layout:layout "probe-row" '(pos 3 :f32))
  (target:target "probe-target" :width 8 :height 8)
  (pass:pass "probe-pass" :program "probe" :target "probe-target"))

(defmethod game:tick ((g probe) seconds)
  (declare (ignore seconds))
  (incf *ticks*))

(defmethod game:teardown ((g probe))
  (incf *torn*))

(defclass silent (game:game) ()
  (:default-initargs :name "silent" :port (1+ +port+) :check-client nil))

(defclass thrower (probe) ()
  (:default-initargs :name "thrower" :port (+ 2 +port+) :check-client nil))

(defmethod game:teardown ((g thrower))
  (error "a deliberate teardown"))

(defun settle (&optional (seconds 0.4))
  (sleep seconds))

;;; Knobs. Nothing checked one until a menu turned an integer knob and the game
;;; it belonged to spent an afternoon drawing a world with one thing in it.

(defvar *float-knob* 1.5)
(defvar *count-knob* 64)
(defvar *turned* 0)

(knob:defknob :probe-float *float-knob*)
(knob:defknob :probe-count *count-knob*)
(knob:defknob :probe-after *float-knob* :after (lambda () (incf *turned*)))

(check "a float knob is floated, whatever it is turned with"
       (progn (knob:knob :probe-float 3)
              (and (typep *float-knob* 'single-float)
                   (= 3.0 *float-knob*))))

(check "an integer knob stays an integer, which is what DOTIMES needs"
       (progn (knob:knob :probe-count 32)
              (and (integerp *count-knob*)
                   (= 32 *count-knob*)
                   (progn (knob:knob :probe-count 15.6)
                          (and (integerp *count-knob*) (= 16 *count-knob*))))))

(check "a knob counted to is a knob that can be counted to"
       (progn (knob:knob :probe-count 5)
              (let ((n 0))
                (dotimes (i *count-knob*) (incf n))
                (= 5 n))))

(check "the after hook runs once the value is set and not before"
       (let ((before *turned*))
         (knob:knob :probe-after 9)
         (and (= (1+ before) *turned*) (= 9.0 *float-knob*))))

(check "a knob nobody declared says which ones there are"
       (handler-case (progn (knob:knob :probe-nothing 1) nil)
         (error (e) (search "PROBE-FLOAT" (princ-to-string e)))))

(check "a game that declares nothing refuses to start"
       (prog1 (null (ignore-errors (serve:start 'silent)))
         (serve:stop)))

(check "the actor system is not booted twice into two systems"
       (progn (actors:boot)
              (let ((first (actors:system)))
                (prog1 (eq first (actors:boot))
                  (actors:leave)))))

(check "repeating without a wheel is an error and not a silent nothing"
       (progn (actors:leave)
              (null (ignore-errors
                     (actors:repeat 0.1 (lambda (s) (declare (ignore s)))
                                    :as :probe-none)))))

(let ((g (serve:start 'probe)))

  (check "start answers a started game and records it"
         (and (typep g 'probe) (game:startedp g) (eq g (serve:current))))

  (check "setup ran before the socket opened"
         (and (pass:named "probe-pass") (layout:named "probe-row")))

  (check "the tick is registered under the engine's name"
         (member :lisp-graphics-game (actors:ticks)))

  (check "a look's sequence is remembered for its client as it is handed on"
         (progn
           (funcall (d:at (sock:handlers) "look") "someone"
                    (lisp-graphics/wire/frame:build "look" :dx 1.0 :dy 0.0 :buttons 0 :seq 9))
           (eql 9 (serve:acked "someone"))))

  (check "and forgotten once that client is gone"
         (progn (sock:release-client-state "someone") (eql 0 (serve:acked "someone"))))

  (check "an act's sequence is remembered for its client as it is handed on"
         (progn
           (funcall (d:at (sock:handlers) "act") "someone"
                    (lisp-graphics/wire/frame:build "act" :name "KeyW" :action "accel" :down t
                                                 :x 0.0 :y 0.0 :seq 14))
           (eql 14 (serve:acked-act "someone"))))

  (check "and that one is forgotten with its client too"
         (progn (sock:release-client-state "someone") (eql 0 (serve:acked-act "someone"))))

  (setf *ticks* 0)
  (settle)
  (check "the tick actually fires" (plusp *ticks*))

  (check "redefining the tick method is live with no restart"
         (progn
           (eval '(defmethod lisp-graphics/game/protocol:tick
                      ((g lisp-graphics/test/lifecycle::probe) seconds)
                    (declare (ignore seconds))
                    (incf lisp-graphics/test/lifecycle::*ticks* 100)))
           (setf *ticks* 0)
           (settle)
           (prog1 (and (plusp *ticks*) (zerop (mod *ticks* 100)))
             (eval '(defmethod lisp-graphics/game/protocol:tick
                        ((g lisp-graphics/test/lifecycle::probe) seconds)
                      (declare (ignore seconds))
                      (incf lisp-graphics/test/lifecycle::*ticks*))))))

  (check "the default declared order puts programs and textures before the graph"
         (let* ((pairs (game:declared g))
                (types (mapcar (lambda (pair)
                                 (lisp-graphics/wire/frame:frame-type (cdr pair)))
                               pairs))
                (shaders (position "shaders" types :test #'string=))
                (render (position "render" types :test #'string=)))
           (and shaders render (< shaders render))))

  (check "starting again does not leave two ticks running"
         (let ((again (serve:start 'probe)))
           (prog1 (and (= 1 (length (actors:ticks))) (not (eq again g)))
             (setf g again))))

  (check "a registry change resends without the game wiring anything"
         (let ((heard '()))
           (registry:watch :lifecycle-probe
                           (lambda (kind name) (push (cons kind name) heard)))
           (unwind-protect
                (progn (layout:layout "probe-row" '(pos 3 :f32) '(uv 2 :f32))
                       (equal '(:layout . "probe-row") (first heard)))
             (registry:unwatch :lifecycle-probe))))

  (setf *torn* 0)
  (serve:stop)
  (check "stop tears the game down and clears it" (and (= 1 *torn*) (null (serve:current))))
  (check "stop cancels the tick" (null (actors:ticks)))
  (check "stop leaves the actor system down" (not (actors:runningp))))

(let ((g (serve:start 'thrower)))
  (declare (ignore g))
  (serve:stop)
  (check "a throwing teardown does not stop the rest of the stop"
         (and (null (serve:current))
              (not (actors:runningp))
              (null (actors:ticks)))))

(check "restart keeps the port it was running on"
       (let ((g (serve:start 'probe :port (+ 3 +port+))))
         (declare (ignore g))
         (let ((back (serve:restart)))
           (prog1 (= (+ 3 +port+) (game:port-of back))
             (serve:stop)))))

(check "restart with nothing running and no class named is an error"
       (null (ignore-errors (serve:restart))))

(format t "~&~d checks, ~d failures~%" *checks* *failures*)
(sb-ext:exit :code (if (plusp *failures*) 1 0))
