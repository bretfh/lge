(load (merge-pathnames "headless.lisp" *load-truename*))
(defpackage #:lisp-graphics/test/live-harness
  (:use #:cl)
  (:local-nicknames (#:d #:lisp-graphics/data)
                    (#:jzon #:com.inuoe.jzon)
                    (#:wsd #:websocket-driver))
  (:documentation "A real browser, driven, and a way to ask it what it holds.

The same protocol harness test/shots.lisp uses, with one thing added: the page
carries a whole Lisp image of its own, so a question about what the client
believes can be asked in Lisp rather than reconstructed from the DOM.
JSCL.EVALUATESTRING reads and evaluates in the page, so LISP-GRAPHICS/CLIENT/MESH:*MESHES*
and the GL context itself are both reachable, and an assertion can be made about
the thing the browser is actually holding instead of about the frame the server
thinks it sent.

Every question goes through PAGE-JS, which wraps a fragment of JavaScript with a
one letter helper L for evaluating Lisp. A question that throws answers a string
beginning ERR rather than killing the run, because a check that cannot read the
page has failed and should say what it could not read.")
  (:export #:open-page #:close-page #:page-js #:page-until #:page-steady
           #:*reply-seconds* #:said #:fault-text #:shoot #:erred-p #:click))
(in-package #:lisp-graphics/test/live-harness)

(defvar *chrome* nil)
(defvar *socket* nil)
(defvar *answers* (d:table))
(defvar *next* (d:box 0))
(defvar *said* (d:box '()))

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

(defvar *debug-port* nil)

(defun launch (url port)
  (when *chrome* (error "Close the previous headless browser before launching another"))
  (setf *chrome* (lisp-graphics/test/headless:start url port)
        *debug-port* port))

(defun page-socket (port)
  (loop :repeat 150
        :for text := (sh "curl" "-sf"
                         (format nil "http://127.0.0.1:~a/json/list" port))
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

(defvar *reply-seconds* 20
  "Deadline for one DevTools reply, including first-use shader compilation and readback.")

(defun ask (method &optional params)
  (let ((table (make-hash-table :test 'equal))
        (id (d:swap! *next* #'1+)))
    (setf (gethash "id" table) id
          (gethash "method" table) method)
    (when params (setf (gethash "params" table) params))
    (wsd:send *socket* (jzon:stringify table))
    (loop :repeat (ceiling *reply-seconds* .05)
          :for answer := (d:at (d:all *answers*) id)
          :when answer :do (return-from ask answer)
          :do (sleep 0.05))
    (error "chrome did not answer ~a" method)))

(defun evaluate (expression)
  (let ((params (make-hash-table :test 'equal)))
    (setf (gethash "expression" params) expression
          (gethash "returnByValue" params) t)
    (let* ((answer (ask "Runtime.evaluate" params))
           (result (gethash "result" answer))
           (inner (and result (gethash "result" result))))
      (and inner (gethash "value" inner)))))

(defun page-js (body)
  "BODY, run in the page, with L for evaluating a string of Lisp there.

The JavaScript is wrapped rather than sent bare so that every caller gets the
same two things: L, which reads and evaluates Lisp in the page's own image, and
a catch that turns a thrown question into a readable answer. A check whose
question threw sees ERR and the message, which is a diagnosis; a check whose
question silently answered undefined is a check that proves nothing."
  (evaluate (format nil "(function(){function L(s){return jscl.evaluateString(s)}~
                         try{~a}catch(e){return 'ERR '+e}})()"
                    body)))

(defun erred-p (value)
  (and (stringp value) (>= (length value) 3) (string= "ERR" value :end2 3)))

(defun page-until (body test &key (seconds 8.0))
  "Ask BODY of the page until TEST likes the answer, or until SECONDS is up.

Polling and not sleeping, because every row of the matrix is a race between a
redefinition and a socket, and a fixed wait is either slower than it needs to be
or shorter than it needs to be on the one machine that matters."
  (let ((last nil))
    (loop :repeat (max 1 (round (/ seconds 0.15)))
          :do (setf last (page-js body))
              (when (funcall test last) (return-from page-until last))
              (sleep 0.15))
    last))

(defun page-steady (body seconds)
  "What the page says after SECONDS have gone by with nothing polled.

For the case where the assertion is that nothing arrived. There is no polling to
be done for an absence: the only honest way to say a frame did not come is to
wait longer than one would have taken and then look."
  (sleep seconds)
  (page-js body))

(defun %mouse (kind x y)
  (let ((params (make-hash-table :test 'equal)))
    (setf (gethash "type" params) kind
          (gethash "x" params) x
          (gethash "y" params) y
          (gethash "button" params) "left"
          (gethash "buttons" params) (if (string= kind "mouseReleased") 0 1)
          (gethash "clickCount" params) 1)
    (ask "Input.dispatchMouseEvent" params)))

(defun click (x y)
  "A real press and release at X Y in the viewport, through the browser.

Input.dispatchMouseEvent AND NOT A SYNTHETIC EVENT. A dispatchEvent built in the
page carries isTrusted false, does not go through hit testing, and cannot ask
for pointer lock -- so a check built on one proves that a listener was called
and nothing at all about whether a click would have reached it. This goes in
where the operating system's would."
  (%mouse "mousePressed" x y)
  (%mouse "mouseReleased" x y)
  t)

(defun said ()
  (reverse (d:held *said*)))

(defun fault-text ()
  (evaluate "(document.getElementById('fault')||{}).textContent||''"))

(defun shoot (out)
  "The compositor's picture of the page, written to OUT, and its size in bytes."
  (let* ((answer (ask "Page.captureScreenshot"))
         (result (gethash "result" answer))
         (data (and result (gethash "data" result))))
    (unless data (error "no screenshot in chrome's answer"))
    (let ((bytes (unbase64 data)))
      (ensure-directories-exist out)
      (with-open-file (s out :direction :output :element-type '(unsigned-byte 8)
                             :if-exists :supersede)
        (write-sequence bytes s))
      bytes)))

(defun close-page (&optional (port *debug-port*))
  "Close this test's browser even if its DevTools connection has stalled."
  (unwind-protect
       (unwind-protect
            (when *socket*
              ;; Browser.close can close the socket before sending a reply.
              (ignore-errors (wsd:send *socket* "{\"id\":0,\"method\":\"Browser.close\"}"))
              (ignore-errors (wsd:close-connection *socket*)))
         (lisp-graphics/test/headless:stop *chrome* port))
    (setf *socket* nil *chrome* nil *debug-port* nil)))

(defun open-page (url port &key (seconds 25.0))
  "Open URL in a real headless browser and wait until its client has a graph.

Answers T once the page holds a render graph, which is the first moment any
question about what it believes has an answer. Waiting on the graph and not on
the clock: the handshake, the shaders frame and the render frame are three
round trips, and a fixed sleep long enough for the slowest machine is a wait
every other machine pays on every run."
  (setf *said* (d:box '())
        *answers* (d:table))
  (launch url port)
  (let ((connected nil))
    (unwind-protect
         (progn
           (connect (page-socket port))
           (ask "Runtime.enable")
           (let ((up (page-until "return L('(if (lisp-graphics/client/render:graph-p) 1 0)')"
                                 (lambda (v) (eql v 1))
                                 :seconds seconds)))
             ;; Benchmarks may intentionally keep a slow page after a timeout.
             (setf connected t)
             (eql up 1)))
      (unless connected (close-page port)))))
