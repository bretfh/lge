(require :asdf)
(asdf:load-system :lisp-graphics/browser)

(defpackage #:lisp-graphics/test/relay
  (:use #:cl)
  (:local-nicknames (#:d #:lisp-graphics/data)
                    (#:frame #:lisp-graphics/wire/frame)
                    (#:fault #:lisp-graphics/run/fault)
                    (#:relay #:lisp-graphics/serve/relay)
                    (#:sock #:lisp-graphics/serve/socket)
                    (#:jzon #:com.inuoe.jzon)
                    (#:wsd #:websocket-driver)))
(in-package #:lisp-graphics/test/relay)

(defvar *checks* 0)
(defvar *failures* 0)
(defparameter +http+ (+ 8300 (random 400)))
(defparameter +tcp+ (+ 8700 (random 400)))
(defparameter +patience+ 3.0)

(defun fail (fmt &rest args)
  (incf *failures*)
  (format *error-output* "~&FAIL  ~?~%" fmt args))

(defmacro check (name form)
  `(progn (incf *checks*)
          (handler-case (unless ,form (fail "~a" ,name))
            (error (e) (fail "~a~%      ~a" ,name e)))))

(defun await (box)
  (loop :with due := (+ (get-internal-real-time)
                        (* +patience+ internal-time-units-per-second))
        :until (or (d:held box) (> (get-internal-real-time) due))
        :do (sleep 0.02))
  (d:held box))

(defun as-sly ()
  (usocket:socket-connect "127.0.0.1" +tcp+ :element-type '(unsigned-byte 8)))

(defun as-browser (heard)
  (let ((client (wsd:make-client (format nil "ws://localhost:~a/slynk" +http+))))
    (wsd:on :message client (lambda (text) (d:put! heard text)))
    (wsd:start-connection client)
    (sleep 0.4)
    client))

(defun report-and-exit ()
  (format t "~&~d checks, ~d failures~%" *checks* *failures*)
  (sb-ext:exit :code (if (plusp *failures*) 1 0)))

(sock:start :port +http+ :check-client nil)
(relay:start :port +tcp+)
(sleep 0.5)

(unwind-protect
     (progn

(check "loopback is loopback and nothing else is"
       (and (relay::loopback-p '(:remote-addr "127.0.0.1"))
            (relay::loopback-p '(:remote-addr "::1"))
            (not (relay::loopback-p '(:remote-addr "10.0.0.4")))
            (not (relay::loopback-p '(:remote-addr "192.168.1.9")))))

(check "the relay took the /slynk route and left the rest alone"
       (and (member #'relay:route (sock:routes))
            (null (relay:route '(:remote-addr "127.0.0.1") "/"))
            (null (relay:route '(:remote-addr "127.0.0.1") "/client.js"))))

(check "the game socket still answers its own path"
       (let ((got (d:box nil))
             (client (wsd:make-client (format nil "ws://localhost:~a/" +http+))))
         (wsd:on :message client
                 (lambda (text) (d:put! got (frame:frame-type (jzon:parse text)))))
         (wsd:start-connection client)
         (await got)
         (handler-case (wsd:close-connection client) (error () nil))
         (equal "welcome" (d:held got))))

(check "sly reaches the browser, with the length prefix taken off"
       (let* ((heard (d:box nil))
              (browser (as-browser heard))
              (sly (as-sly)))
         (relay::write-packet (usocket:socket-stream sly) "(:ping 1)")
         (await heard)
         (handler-case (wsd:close-connection browser) (error () nil))
         (usocket:socket-close sly)
         (equal "(:ping 1)" (d:held heard))))

(check "the browser reaches sly, with the length prefix put back on"
       (let* ((heard (d:box nil))
              (browser (as-browser heard))
              (sly (as-sly))
              (stream (usocket:socket-stream sly)))
         (sleep 0.3)
         (wsd:send browser "(:return (:ok nil) 1)")
         (let ((back (relay::read-packet stream)))
           (handler-case (wsd:close-connection browser) (error () nil))
           (usocket:socket-close sly)
           (equal "(:return (:ok nil) 1)" back))))

(check "the prefix counts octets, so a packet after a wide one still reads"
       (let* ((wide (concatenate 'string "(:ok \"" (string (code-char 233))
                                 (string (code-char 8212)) " caf" (string (code-char 233))
                                 "\")"))
              (after "(:ok \"plain\")")
              (heard (d:box nil))
              (browser (as-browser heard))
              (sly (as-sly))
              (stream (usocket:socket-stream sly)))
         (relay::write-packet stream wide)
         (unless (equal wide (await heard))
           (fail "the wide packet itself did not arrive intact"))
         (d:put! heard nil)
         (relay::write-packet stream after)
         (let ((second (await heard)))
           (handler-case (wsd:close-connection browser) (error () nil))
           (usocket:socket-close sly)
           (equal after second))))

(check "a second sly connection takes over without killing the first"
       (let* ((heard (d:box nil))
              (browser (as-browser heard))
              (one (as-sly))
              (two (as-sly)))
         (sleep 0.3)
         (relay::write-packet (usocket:socket-stream two) "(:from-two)")
         (await heard)
         (handler-case (wsd:close-connection browser) (error () nil))
         (usocket:socket-close one)
         (usocket:socket-close two)
         (equal "(:from-two)" (d:held heard))))

(check "a packet with no browser attached is dropped and does not throw"
       (let ((sly (as-sly)))
         (sleep 0.3)
         (relay::write-packet (usocket:socket-stream sly) "(:nobody-home)")
         (sleep 0.3)
         (usocket:socket-close sly)
         (relay:running-p)))

       nil)
  (progn (relay:stop) (sock:stop)))

(report-and-exit)
