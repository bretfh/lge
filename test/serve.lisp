(require :asdf)
(asdf:load-system :lisp-graphics/browser)

(defpackage #:lisp-graphics/test/serve
  (:use #:cl)
  (:local-nicknames (#:d #:lisp-graphics/data)
                    (#:frame #:lisp-graphics/wire/frame)
                    (#:fault #:lisp-graphics/run/fault)
                    (#:sock #:lisp-graphics/serve/socket)
                    (#:asset #:lisp-graphics/serve/asset)
                    (#:jzon #:com.inuoe.jzon)
                    (#:wsd #:websocket-driver)))
(in-package #:lisp-graphics/test/serve)

(defvar *checks* 0)
(defvar *failures* 0)
(defparameter +port+ (+ 8600 (random 90))
  "A fresh port each run. Two of these racing on a fixed port is a failure that
looks like a broken handshake and is not one.")
(defparameter +patience+ 3.0
  "Seconds to wait for a frame before calling it lost. Generous: a slow machine
under load is not a failing handshake, and a test that flakes gets ignored.")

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

(defun converse (say)
  "Open a socket, collect what the server says, and answer the frames in order.
SAY is called with the parsed WELCOME and answers the text to send back, or NIL
to send nothing."
  (let ((got (d:box '()))
        (done (d:box nil))
        (client (wsd:make-client (format nil "ws://localhost:~a/" +port+))))
    (wsd:on :message client
            (lambda (text)
              (fault:attempt
               (lambda ()
                 (let ((parsed (jzon:parse text)))
                   (d:swap! got (lambda (all) (append all (list parsed))))
                   (when (string= "welcome" (frame:frame-type parsed))
                     (let ((reply (funcall say parsed)))
                       (when reply (wsd:send client reply))))
                   (when (string= "fault" (frame:frame-type parsed))
                     (d:put! done t))))
               "a frame the harness was reading")))
    (wsd:start-connection client)
    (await done)
    (sleep 0.3)
    (handler-case (wsd:close-connection client) (error () nil))
    (d:held got)))

(defun of-type (frames type)
  (find type frames :key #'frame:frame-type :test #'string=))

(defun report-and-exit ()
  (format t "~&~d checks, ~d failures~%" *checks* *failures*)
  (sb-ext:exit :code (if (plusp *failures*) 1 0)))

(sock:start :port +port+ :check-client nil)
(sleep 0.5)

(unwind-protect
     (progn

(check "a second image will not start on a port that is already answering"
       (handler-case (progn (sock:start :port +port+ :check-client nil) nil)
         (error (e) (search "already listening" (princ-to-string e)))))

(check "and the one that was already there is still the one serving"
       (let ((text (uiop:run-program (list "curl" "-sf"
                                           (format nil "http://localhost:~a/" +port+))
                                     :output :string :ignore-error-status t)))
         (search "<canvas" text)))

(check "the page is served"
       (let ((text (uiop:run-program (list "curl" "-sf"
                                           (format nil "http://localhost:~a/" +port+))
                                     :output :string)))
         (and (search "<canvas" text)
              (search "/client.js" text)
              (search "/jscl.js" text))))

(defun status-of (path)
  (uiop:run-program (list "curl" "-s" "-o" "/dev/null" "-w" "%{http_code}"
                          (format nil "http://localhost:~a~a" +port+ path))
                    :output :string :ignore-error-status t))

(check "the bundle route answers about the bundle and does not invent one"
       (let ((code (status-of "/client.js"))
             (built (probe-file (lisp-graphics/serve/page:static-path "client.js"))))
         (if built (string= "200" code) (string= "404" code))))

(check "the page names its bundle by the hash of the bytes and not by the clock"
       (let ((held (lisp-graphics/serve/page:bundle "client.js")))
         (or (null held)
             (let ((url (lisp-graphics/serve/page:asset-url "/client.js")))
               (and (search (car held) url)
                    (string= (car held) (lisp-graphics/serve/digest:hash-of (cdr held)))
                    (not (search (princ-to-string
                                  (file-write-date
                                   (lisp-graphics/serve/page:static-path "client.js")))
                                 url)))))))

(check "the bundle is immutable under its hash and never answers 304 out of a 1970 date"
       (or (null (lisp-graphics/serve/page:bundle "client.js"))
           (let ((headers (uiop:run-program
                           (list "curl" "-s" "-I" "-H" "If-Modified-Since: Thu, 01 Jan 1970 00:00:01 GMT"
                                 (format nil "http://localhost:~a/client.js?v=x" +port+))
                           :output :string :ignore-error-status t)))
             (and (search "200" (subseq headers 0 (min 20 (length headers))))
                  (search "immutable" headers)
                  (not (search "304" (subseq headers 0 (min 20 (length headers)))))))))

(check "the page itself is no-cache, so a browser always asks for the current one"
       (let ((headers (uiop:run-program
                       (list "curl" "-s" "-I" (format nil "http://localhost:~a/" +port+))
                       :output :string :ignore-error-status t)))
         (and (search "no-cache" headers) t)))

(check "a path nobody claimed is a 404"
       (string= "404" (status-of "/nothing/here")))

(defun file-octets (path)
  (with-open-file (in path :element-type '(unsigned-byte 8))
    (let ((out (make-array (file-length in) :element-type '(unsigned-byte 8))))
      (read-sequence out in)
      out)))

(check "an asset comes back over http as the octets it went in as"
       (let ((bytes (make-array 4096 :element-type '(unsigned-byte 8)))
             (path (merge-pathnames "test/scratch-asset.bin"
                                    (asdf:system-source-directory :lisp-graphics))))
         (dotimes (i 4096) (setf (aref bytes i) (mod (* 7 i) 256)))
         (asset:serve)
         (unwind-protect
              (let* ((url (asset:asset "serve-probe" bytes))
                     (code (uiop:run-program
                            (list "curl" "-s" "-o" (namestring path)
                                  "-w" "%{http_code}"
                                  (format nil "http://localhost:~a~a" +port+ url))
                            :output :string :ignore-error-status t)))
                (and (string= "200" code)
                     (equalp bytes (file-octets path))
                     (string= "404"
                              (status-of "/asset/serve-probe/0000000000000000"))
                     (string= "404" (status-of "/asset/nobody/0"))))
           (asset:forget "serve-probe")
           (asset:unserve)
           (when (probe-file path) (delete-file path)))))

(check "a socket is welcomed, and told what this image is built from"
       (let* ((frames (converse (lambda (w) (declare (ignore w)) nil)))
              (welcome (of-type frames "welcome")))
         (and welcome
              (stringp (frame:read-of "welcome" "id" welcome))
              (eql (frame:schema-hash)
                   (frame:read-of "welcome" "schema" welcome)))))

(check "a client that agrees is not faulted"
       (let ((frames (converse
                      (lambda (w)
                        (declare (ignore w))
                        (jzon:stringify
                         (frame:build "hello" :schema (frame:schema-hash)))))))
         (null (of-type frames "fault"))))

(check "a client built from other sources is refused, by name"
       (let* ((frames (converse
                       (lambda (w)
                         (declare (ignore w))
                         (jzon:stringify (frame:build "hello" :schema 1)))))
              (fault (of-type frames "fault")))
         (and fault
              (string= "schema" (frame:read-of "fault" "about" fault))
              (search "make client" (frame:read-of "fault" "detail" fault)))))

(check "a refused client is dropped rather than left connected"
       (progn (sleep 0.3)
              (d:emptyp (d:all (sock:clients sock:*server*)))))

(check "a frame nobody handles does not take the socket down"
       (let ((frames (converse
                      (lambda (w)
                        (declare (ignore w))
                        "{\"type\":\"nothing-handles-this\"}"))))
         (of-type frames "welcome")))

(check "a registered handler is what runs"
       (let ((heard (d:box nil)))
         (sock:on "custom" (lambda (id f) (declare (ignore id f)) (d:put! heard t)))
         (converse (lambda (w) (declare (ignore w)) "{\"type\":\"custom\"}"))
         (sock:forget "custom")
         (d:held heard)))
(check "a ping is answered from the socket layer with what it carried"
       (let* ((frames (converse
                       (lambda (w)
                         (declare (ignore w))
                         (jzon:stringify (frame:build "ping" :stamp 4242 :seq 7)))))
              (pong (of-type frames "pong")))
         (and pong
              (eql 4242 (frame:read-of "pong" "stamp" pong))
              (eql 7 (frame:read-of "pong" "seq" pong)))))

       nil)
  (sock:stop))

(report-and-exit)
