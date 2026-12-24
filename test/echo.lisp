(require :asdf)
(asdf:load-system :lisp-graphics/browser)

(defpackage #:lisp-graphics/test/echo
  (:use #:cl)
  (:local-nicknames (#:d #:lisp-graphics/data)
                    (#:echo #:lisp-graphics/serve/echo)
                    (#:sock #:lisp-graphics/serve/socket)
                    (#:meter #:lisp-graphics/serve/meter)
                    (#:frame #:lisp-graphics/wire/frame)
                    (#:view #:lisp-graphics/wire/view)
                    (#:fault #:lisp-graphics/run/fault)
                    (#:jzon #:com.inuoe.jzon)
                    (#:wsd #:websocket-driver)))
(in-package #:lisp-graphics/test/echo)

(defvar *checks* 0)
(defvar *failures* 0)

(defparameter +port+ (+ 8800 (random 100))
  "A fresh port in this worktree's own range each run. Two of these racing on one
port is a failure that looks like a broken handshake and is not one.")

(defun fail (fmt &rest args)
  (incf *failures*)
  (format *error-output* "~&FAIL  ~?~%" fmt args))

(defmacro check (name form)
  `(progn (incf *checks*)
          (handler-case (unless ,form (fail "~a" ,name))
            (error (e) (fail "~a~%      ~a" ,name e)))))

;;; The mechanism on its own, with no socket anywhere near it. SENDP is the
;;; whole of it: it answers whether these bytes should go to this client under
;;; this key, and remembers them if they do.

(check "retiring one state frees capacity and redeclaration is sent"
       (let ((echo:*bound* 2))
         (unwind-protect
           (progn
             (echo:sendp "retired" "keep" "a")
             (echo:sendp "retired" "gone" "b")
             (assert (echo:fullp "retired"))
             (echo:forget-key "retired" "gone")
             (and (= 1 (echo:count-of "retired"))
                  (not (echo:sendp "retired" "keep" "a"))
                  (echo:sendp "retired" "gone" "b")))
           (echo:forget "retired"))))

(check "the same payload under one key goes once"
       (progn
         (echo:forget "unit-a")
         (and (echo:sendp "unit-a" "world/cube" "abc")
              (not (echo:sendp "unit-a" "world/cube" "abc"))
              (not (echo:sendp "unit-a" "world/cube" "abc")))))

(check "a payload that changed goes"
       (progn
         (echo:forget "unit-b")
         (and (echo:sendp "unit-b" "world/cube" "abc")
              (not (echo:sendp "unit-b" "world/cube" "abc"))
              (echo:sendp "unit-b" "world/cube" "abd")
              (not (echo:sendp "unit-b" "world/cube" "abd")))))

(check "a payload that changed and changed back goes both times"
       (progn
         (echo:forget "unit-c")
         (and (echo:sendp "unit-c" "hud/quad" "one")
              (echo:sendp "unit-c" "hud/quad" "two")
              (echo:sendp "unit-c" "hud/quad" "one"))))

(check "two keys do not cancel each other"
       (progn
         (echo:forget "unit-d")
         (and (echo:sendp "unit-d" "label/quad" "same bytes")
              (echo:sendp "unit-d" "hud/quad" "same bytes")
              (not (echo:sendp "unit-d" "label/quad" "same bytes"))
              (not (echo:sendp "unit-d" "hud/quad" "same bytes")))))

(check "two clients do not cancel each other"
       (progn
         (echo:forget "unit-e")
         (echo:forget "unit-f")
         (and (echo:sendp "unit-e" "world/cube" "abc")
              (echo:sendp "unit-f" "world/cube" "abc")
              (not (echo:sendp "unit-e" "world/cube" "abc")))))

(check "a forced send goes regardless, and is still remembered"
       (progn
         (echo:forget "unit-g")
         (and (echo:sendp "unit-g" "world/cube" "abc")
              (not (echo:sendp "unit-g" "world/cube" "abc"))
              (echo:sendp "unit-g" "world/cube" "abc" t)
              (echo:sendp "unit-g" "world/cube" "abc" t)
              (not (echo:sendp "unit-g" "world/cube" "abc")))))

(check "a frame with no key is not remembered and always goes"
       (progn
         (echo:forget "unit-h")
         (and (echo:sendp "unit-h" nil "abc")
              (echo:sendp "unit-h" nil "abc")
              (null (echo:keys-of "unit-h")))))

(check "switched off, everything goes"
       (let ((echo:*on* nil))
         (echo:forget "unit-i")
         (and (echo:sendp "unit-i" "world/cube" "abc")
              (echo:sendp "unit-i" "world/cube" "abc"))))

(check "a client that goes is forgotten"
       (progn
         (echo:forget "unit-j")
         (echo:sendp "unit-j" "world/cube" "abc")
         (and (equal '("world/cube") (echo:keys-of "unit-j"))
              (progn (echo:forget "unit-j")
                     (and (null (echo:keys-of "unit-j"))
                          (null (echo:held "unit-j" "world/cube"))
                          (echo:sendp "unit-j" "world/cube" "abc"))))))

(check "the bound holds, and a key past it sends every time"
       (let ((echo:*bound* 4))
         (echo:forget "unit-k")
         (dotimes (i 4) (echo:sendp "unit-k" (format nil "key-~d" i) "abc"))
         (and (= 4 (echo:count-of "unit-k"))
              (echo:fullp "unit-k")
              (echo:sendp "unit-k" "key-past" "abc")
              (echo:sendp "unit-k" "key-past" "abc")
              (= 4 (echo:count-of "unit-k"))
              (not (echo:sendp "unit-k" "key-0" "abc")))))

(check "the bound is a number of keys and not a number of clients"
       (let ((echo:*bound* 2))
         (echo:forget "unit-l")
         (echo:forget "unit-m")
         (echo:sendp "unit-l" "a" "x")
         (echo:sendp "unit-l" "b" "x")
         (echo:sendp "unit-m" "a" "x")
         (echo:sendp "unit-m" "b" "x")
         (and (= 2 (echo:count-of "unit-l")) (= 2 (echo:count-of "unit-m")))))

(check "clearing forgets every client"
       (progn
         (echo:sendp "unit-n" "a" "x")
         (echo:clear)
         (null (echo:keys-of "unit-n"))))

;;; Two threads asking at once. A tick broadcasting while a join handler greets
;;; the same client is the ordinary case rather than a rare one, so the answer
;;; has to be right when both arrive together and not only when they queue.

(defparameter +racers+ 32
  "Threads offering one payload at one instant. Enough that a read followed by a
write loses reliably: with the decision and the remembering apart, every thread
that reads before any of them writes is told to send, and thirty-two of them
starting together nearly all do.")

(defun %together (n function)
  "Call FUNCTION with each of the numbers below N, in N threads that start as
close to at once as they can be made to, and answer what each returned.

The latch is what makes this a race rather than a sequence. Threads made in a
loop otherwise start staggered by however long MAKE-THREAD takes, which is long
enough that each one finishes before the next begins and the check then passes
against code that has no business passing it."
  (let ((go (d:box nil)))
    (mapcar #'bordeaux-threads:join-thread
            (loop :for i :below n
                  :collect (let ((mine i))
                             (bordeaux-threads:make-thread
                              (lambda ()
                                (loop :until (d:held go) :do (sleep 0.0001))
                                (funcall function mine))
                              :name "echo racer"))
                  :finally (d:put! go t)))))

(check "many threads offering one payload are answered yes exactly once"
       (progn
         (echo:forget "race-a")
         (= 1 (count t (%together +racers+
                                  (lambda (i)
                                    (declare (ignore i))
                                    (echo:sendp "race-a" "world/cube" "abc")))))))

(check "a racing key is remembered once and the payload is the one offered"
       (and (equal '("world/cube") (echo:keys-of "race-a"))
            (string= "abc" (echo:held "race-a" "world/cube"))))

(defmacro with-bound ((n) &body body)
  "Run BODY with the bound globally at N, and put it back afterwards.

SETF AND NOT A LET, AND THAT IS THE WHOLE OF WHY THIS MACRO EXISTS. A special
bound with LET is bound in the binding thread and in no other, so a racer made
inside one reads the global and the checks above it silently exercise a bound of
sixty-four while claiming to exercise one of eight. Every other check in this
file may use LET; the ones that make threads may not."
  (let ((was (gensym "WAS")))
    `(let ((,was echo:*bound*))
       (setf echo:*bound* ,n)
       (unwind-protect (progn ,@body)
         (setf echo:*bound* ,was)))))

(check "threads racing for the last slot do not push a client past the bound"
       (with-bound (8)
         (echo:forget "race-b")
         (dotimes (i 7) (echo:sendp "race-b" (format nil "key-~d" i) "abc"))
         (let ((answers (%together +racers+
                                   (lambda (i)
                                     (echo:sendp "race-b"
                                                 (format nil "late-~d" i)
                                                 "abc")))))
           (and (= 8 (echo:count-of "race-b"))
                (= +racers+ (count-if-not #'null answers))))))

(check "the key a draw list lands under is the client's own"
       (and (string= "world/cube" (view:draws-key "world" "cube"))
            (string= "hud/quad" (view:draws-key "hud" "quad"))
            (not (string= (view:draws-key "hud" "quad")
                          (view:draws-key "label" "quad")))))

;;; And the same mechanism through the socket, because a comparison that is
;;; right and not called is worth nothing. A real websocket client connects,
;;; answers the handshake, says it has drawn, and counts what arrives.

(defstruct (peer (:constructor %peer (socket got)))
  socket
  got)

(defun open-peer ()
  "A client that agrees about the schema and says it has drawn, and the box its
frames land in."
  (let* ((got (d:box '()))
         (socket (wsd:make-client (format nil "ws://localhost:~a/" +port+))))
    (wsd:on :message socket
            (lambda (text)
              (fault:attempt
               (lambda ()
                 (let* ((parsed (jzon:parse text))
                        (type (frame:frame-type parsed)))
                   (d:swap! got (lambda (all) (cons type all)))
                   (when (string= "welcome" type)
                     (wsd:send socket (jzon:stringify
                                       (frame:build "hello"
                                                    :schema (frame:schema-hash))))
                     (wsd:send socket (jzon:stringify
                                       (frame:build "ready" :frames 1))))))
               "a frame the harness was reading")))
    (wsd:start-connection socket)
    (%peer socket got)))

(defun drew (peer)
  "Wait until the server agrees this client can be broadcast at."
  (declare (ignore peer))
  (loop :repeat 40
        :until (and (sock:ids) (every #'sock:drawing-p (sock:ids)))
        :do (sleep 0.05))
  (sleep 0.1))

(defun quiet (peer)
  (d:put! (peer-got peer) '())
  nil)

(defun counted (peer type)
  (count type (d:held (peer-got peer)) :test #'string=))

(defun settle ()
  (sleep 0.3))

(defun rows (n)
  (make-array n :element-type '(unsigned-byte 8) :initial-element 7))

(defun draw-frame (n)
  (view:draws :pass "world" :mesh "cube" :instances 1
              :layout "cube-rows" :data (rows n)))

(defparameter +key+ (view:draws-key "world" "cube"))

(sock:start :port +port+ :check-client nil)

(unwind-protect
     (let ((a (open-peer)))
       (drew a)
       (settle)

       (check "a keyed broadcast of the same frame arrives once"
              (progn (quiet a)
                     (dotimes (i 5) (sock:broadcast (draw-frame 8) :key +key+))
                     (settle)
                     (= 1 (counted a "draws"))))

       (check "an unkeyed broadcast arrives every time"
              (progn (quiet a)
                     (dotimes (i 5) (sock:broadcast (draw-frame 8)))
                     (settle)
                     (= 5 (counted a "draws"))))

       (check "a keyed broadcast whose rows moved arrives"
              (progn (quiet a)
                     (sock:broadcast (draw-frame 8) :key +key+)
                     (sock:broadcast (draw-frame 9) :key +key+)
                     (sock:broadcast (draw-frame 9) :key +key+)
                     (settle)
                     (= 1 (counted a "draws"))))

       (check "a forced keyed broadcast arrives every time"
              (progn (quiet a)
                     (dotimes (i 3)
                       (sock:broadcast (draw-frame 9) :key +key+ :force t))
                     (settle)
                     (= 3 (counted a "draws"))))

       (check "two keys through the socket do not cancel each other"
              (progn (quiet a)
                     (sock:broadcast (draw-frame 4) :key "hud/quad")
                     (sock:broadcast (draw-frame 4) :key "label/quad")
                     (sock:broadcast (draw-frame 4) :key "hud/quad")
                     (settle)
                     (= 2 (counted a "draws"))))

       (check "a keyed send-to arrives once and its key is remembered"
              (let ((id (first (sock:ids))))
                (quiet a)
                (dotimes (i 4)
                  (sock:send-to id (draw-frame 12) :key "greet/cube"))
                (settle)
                (and (= 1 (counted a "draws"))
                     (echo:held id "greet/cube"))))

       (check "a greeting and the tick behind it do not send the same frame twice"
              (let ((id (first (sock:ids))))
                (quiet a)
                (sock:send-to id (draw-frame 16) :key "world/greeted")
                (sock:broadcast (draw-frame 16) :key "world/greeted")
                (settle)
                (= 1 (counted a "draws"))))

       (check "a frame that was not sent is not counted as bytes on the wire"
              (let* ((id (first (sock:ids)))
                     (before (progn (sock:broadcast (draw-frame 20) :key "metered")
                                    (sleep 0.2)
                                    (meter:bytes-of id))))
                (dotimes (i 5) (sock:broadcast (draw-frame 20) :key "metered"))
                (sleep 0.2)
                (eql before (meter:bytes-of id))))

       (check "a second client is sent what the first is already holding"
              (let ((b (progn (sock:broadcast (draw-frame 8) :key "shared/cube")
                              (settle)
                              (open-peer))))
                (unwind-protect
                     (progn (drew b)
                            (settle)
                            (quiet a)
                            (quiet b)
                            (sock:broadcast (draw-frame 8) :key "shared/cube")
                            (settle)
                            (and (= 0 (counted a "draws"))
                                 (= 1 (counted b "draws"))))
                  (progn (handler-case (wsd:close-connection (peer-socket b))
                           (error () nil))
                         (sleep 0.3)))))

       (check "a client that goes is forgotten by the socket that had it"
              (let ((id (first (sock:ids))))
                (and id
                     (echo:keys-of id)
                     (progn
                       (handler-case (wsd:close-connection (peer-socket a))
                         (error () nil))
                       (sleep 0.4)
                       (and (null (echo:keys-of id))
                            (null (sock:ids)))))))

       (check "stopping the server forgets everyone"
              (progn (echo:sendp "left-over" "a" "x")
                     (sock:stop)
                     (null (echo:keys-of "left-over")))))
  (sock:stop))

(format t "~&~d checks, ~d failures~%" *checks* *failures*)
(sb-ext:exit :code (if (plusp *failures*) 1 0))
