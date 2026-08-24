(require :asdf)
(asdf:load-system :lge2)

(defpackage #:lge2/test/shots
  (:use #:cl)
  (:local-nicknames (#:d #:lge2/data)
                    (#:jzon #:com.inuoe.jzon)
                    (#:wsd #:websocket-driver)))
(in-package #:lge2/test/shots)

(defparameter +port+ 9333)
(defparameter +settle+ 4.0
  "Real seconds to let the page connect, be greeted, and draw.

Real and not virtual. Chrome's --virtual-time-budget races ahead of the network,
so a page whose first frame needs a websocket round trip is screenshotted before
one has happened; and --screenshot on its own fires at load, which is earlier
still. Driving the protocol is the only way to say 'now'.")

(defvar *chrome* nil)
(defvar *socket* nil)
(defvar *answers* (d:table))
(defvar *said* (d:box '())
  "Everything the page logged, oldest last. A blank frame is not a diagnosis,
and the client says what it is doing.")

(defparameter +b64+
  "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/")

(defun unbase64 (text)
  (let ((bits 0) (have 0)
        (out (make-array (floor (* 3 (length text)) 4)
                         :element-type '(unsigned-byte 8) :fill-pointer 0)))
    (loop :for c :across text
          :for v := (position c +b64+)
          :when v
            :do (setf bits (logior (ash bits 6) v))
                (incf have 6)
                (when (>= have 8)
                  (decf have 8)
                  (vector-push (ldb (byte 8 have) bits) out)))
    (coerce out '(simple-array (unsigned-byte 8) (*)))))

(defun sh (&rest words)
  (uiop:run-program words :output :string :ignore-error-status t))

(defun launch (url)
  (setf *chrome*
        (uiop:launch-program
         (list (or (uiop:getenv "CHROME") "google-chrome")
               "--headless=new" "--no-sandbox"
               "--use-angle=swiftshader" "--enable-unsafe-swiftshader"
               "--window-size=1280,720"
               (format nil "--remote-debugging-port=~a" +port+)
               url)
         :output nil :error-output nil)))

(defun page-socket ()
  "The debugger URL of the one page chrome opened, once it has one."
  (loop :repeat 100
        :for text := (sh "curl" "-sf" (format nil "http://127.0.0.1:~a/json/list" +port+))
        :do (let ((targets (and (plusp (length text))
                                (ignore-errors (jzon:parse text)))))
              (when (and targets (plusp (length targets)))
                (loop :for i :below (length targets)
                      :for target := (aref targets i)
                      :when (equal "page" (gethash "type" target))
                        :do (return-from page-socket
                              (gethash "webSocketDebuggerUrl" target)))))
            (sleep 0.2))
  (error "chrome never offered a page to drive"))

(defun connect (url)
  (let ((socket (wsd:make-client url)))
    (wsd:on :message socket
            (lambda (text)
              (let* ((message (jzon:parse text))
                     (id (gethash "id" message))
                     (method (gethash "method" message)))
                (when id (d:keep! *answers* id message))
                (when (equal method "Runtime.consoleAPICalled")
                  (let* ((params (gethash "params" message))
                         (args (and params (gethash "args" params)))
                         (words (loop :for i :below (length args)
                                      :collect (princ-to-string
                                                (gethash "value" (aref args i))))))
                    (d:swap! *said*
                             (lambda (all)
                               (cons (format nil "~{~a~^ ~}" words) all))))))))
    (wsd:start-connection socket)
    (setf *socket* socket)))

(defun ask (id method &optional params)
  (let ((table (make-hash-table :test 'equal)))
    (setf (gethash "id" table) id
          (gethash "method" table) method)
    (when params (setf (gethash "params" table) params))
    (wsd:send *socket* (jzon:stringify table))
    (loop :repeat 300
          :for answer := (d:at (d:all *answers*) id)
          :when answer :do (return-from ask answer)
          :do (sleep 0.05))
    (error "chrome did not answer ~a" method)))

(defun shoot (out)
  (let* ((answer (ask 1 "Page.captureScreenshot"))
         (result (gethash "result" answer))
         (data (and result (gethash "data" result))))
    (unless data (error "no screenshot in chrome's answer"))
    (let ((bytes (unbase64 data)))
      (ensure-directories-exist out)
      (with-open-file (s out :direction :output :element-type '(unsigned-byte 8)
                             :if-exists :supersede)
        (write-sequence bytes s))
      (length bytes))))

(defun look (id expression)
  "What the page says about itself. A blank frame is not a diagnosis."
  (let* ((params (make-hash-table :test 'equal)))
    (setf (gethash "expression" params) expression
          (gethash "returnByValue" params) t)
    (let* ((answer (ask id "Runtime.evaluate" params))
           (result (gethash "result" answer))
           (inner (and result (gethash "result" result))))
      (and inner (gethash "value" inner)))))

(defun report ()
  (format *error-output* "~&      canvas ~a~%      fault  ~s~%      state  ~a~%"
          (look 10 "(function(){var c=document.getElementById('view');
                     return c ? c.width+'x'+c.height : 'no canvas'})()")
          (look 11 "(document.getElementById('fault')||{}).textContent||''")
          (look 12 "(function(){try{
                     var p=jscl.packages['LGE2/CLIENT/RUN'];
                     return p ? 'client package present' : 'no client package'}
                     catch(e){return 'jscl not up: '+e}})()")))

(defun main (url out)
  (launch url)
  (unwind-protect
       (progn (connect (page-socket))
              (ask 2 "Runtime.enable")
              (sleep +settle+)
              (let ((bytes (shoot out)))
                (format t "~&shots: ~a, ~d bytes~%" out bytes)
                (when (< bytes 9000)
                  (format *error-output*
                          "~&FAIL  that is too small to be a drawn frame~%")
                  (report)
                  (format *error-output* "~&      the page said:~%")
                  (dolist (line (reverse (d:held *said*)))
                    (format *error-output* "        ~a~%" line))
                  (sb-ext:exit :code 1))))
    (progn (when *socket* (ignore-errors (wsd:close-connection *socket*)))
           (when *chrome* (uiop:terminate-process *chrome* :urgent t)))))

(main (or (second sb-ext:*posix-argv*) "http://localhost:8090/")
      (or (third sb-ext:*posix-argv*) "output/shot.png"))
(sb-ext:exit :code 0)
