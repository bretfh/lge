(defpackage #:lisp-graphics/client/net
  (:use #:cl #:jscl/ffi #:lisp-graphics/wire/frame)
  (:import-from #:lisp-graphics/client/js #:say #:complain #:aget)
  (:import-from #:lisp-graphics/wire/handshake #:hello #:welcome-schema #:fault-about
                #:fault-detail)
  (:export #:connect #:on #:send #:socket #:connected-p #:*url* #:url #:hang-up
           #:*after-hello* #:act-seq #:*on-send* #:*said* #:*said-ms* #:*before-batch* #:*in-batch*))
(in-package #:lisp-graphics/client/net)

(defvar *socket* nil)
(defvar *handlers* '())
(defvar *handler-at* (new #j:Object))
(defvar *before-batch* nil)
(defvar *in-batch* nil "True only while dispatching the members of one binary tick.")
(defvar *connected* nil)
(defvar *url* nil)
(defvar *quiet* nil
  "Whether this page asked for the close it is about to see.")
(defvar *refused* nil
  "The server's schema, once it has refused this bundle.")
(defvar *wait* 1000)
(defvar *after-hello* nil)
(defvar *said* 0)
(defvar *said-ms* 0.0)

(defparameter +reloaded-for+ "lisp-graphics-reloaded-for"
  "The sessionStorage key under which a page remembers the schema it already
reloaded for, so a bundle the server keeps refusing reloads once and then says
so rather than reloading for ever.")

(defun hang-up ()
  "Close the socket on purpose: nothing below will try to come back from it."
  (setf *quiet* t)
  (unless (or (eq *socket* nil) (eq *socket* #j:null))
    ((oget *socket* "close"))))

(defun %reload ()
  ((oget #j:window:location "reload")))

(defun %remembered ()
  (handler-case
      (let ((v ((oget #j:window:sessionStorage "getItem") (jsstring +reloaded-for+))))
        (if (absent-p v) nil (clstring v)))
    (error () nil)))

(defun %remember (text)
  (handler-case
      ((oget #j:window:sessionStorage "setItem") (jsstring +reloaded-for+)
       (jsstring text))
    (error () nil)))

(defun %refused-close ()
  "Reload for a bundle the server would not talk to, once per schema.

A CACHE CAN HAND THIS PAGE A BUNDLE OLDER THAN THE SERVER, and the right answer
to that is the page fetching itself again, not a person pressing shift and F5.
Once, because a server whose own bundle is stale refuses the fresh one just as
firmly, and a page that reloaded for that would be a page reloading for ever."
  (let ((theirs (clstring (#j:String *refused*))))
    (if (equal (%remembered) theirs)
        (complain (concatenate 'string "reloaded once and still refused at schema "
                               theirs "; the server's bundle is older than its "
                               "image. Run make client there"))
        (progn (%remember theirs)
               (%reload)))))

(defun %retry ()
  "Knock until the server answers, then fetch the page again.

THE PAGE COMES BACK ON ITS OWN. A deploy drops every socket for the minutes it
takes the new image to build its world, and an idle sweep drops one that has
gone quiet; a page that sat there saying socket closed until somebody noticed
was the dead tab this replaces. A reload rather than a greeting into the page
that is already up, because the page that is already up may be the old bundle,
and the reload is what fetches the current one."
  (let ((probe (new #j:WebSocket (jsstring (url)))))
    (setf (oget probe "onopen")
          (lambda (event) (declare (ignore event)) (%reload)))
    (setf (oget probe "onerror")
          (lambda (event) (declare (ignore event)) nil))
    (setf (oget probe "onclose")
          (lambda (event) (declare (ignore event)) (%retry-later)))))

(defun %retry-later ()
  (#j:setTimeout (lambda () (%retry)) *wait*)
  (setf *wait* (min 10000 (* 2 *wait*))))

(defun url ()
  "The socket this page came from. Derived rather than configured: a bundle with
a host written into it is a bundle that only works on one machine."
  (or *url*
      (let* ((loc #j:window:location)
             (protocol (clstring (oget loc "protocol")))
             (host (clstring (oget loc "host"))))
        (concatenate 'string (if (string= "https:" protocol) "wss://" "ws://")
                     host "/"))))

(defun socket () *socket*)

(defun connected-p () *connected*)

(defun on (type function)
  "Say what to do with a frame of TYPE. FUNCTION takes the parsed frame."
  (setf *handlers* (cons (cons type function)
                         (remove type *handlers* :key #'car :test #'string=))
        (oget *handler-at* type) function)
  type)

(defvar *act-seq* 0)
(defvar *on-send* '())

(defun act-seq () *act-seq*)

(defun send (frame)
  (when *connected*
    (when (string= (clstring (oget frame "type")) "act")
      (setf *act-seq* (+ *act-seq* 1)
            (oget frame "seq") *act-seq*))
    (dolist (hook *on-send*) (funcall hook frame))
    ((oget *socket* "send") (#j:JSON:stringify frame))))

(defun %welcome (parsed)
  (let ((theirs (welcome-schema parsed))
        (ours (schema-hash)))
    (send (hello :schema ours))
    (when *after-hello* (funcall *after-hello*))
    (if (eql theirs ours)
        (%remember "")
        (setf *refused* theirs))
    (unless (eql theirs ours)
      (complain (concatenate 'string
                             "this bundle is schema " (clstring (#j:String ours))
                             " and the server is " (clstring (#j:String theirs))
                             "; run make client")))))

(defun %fault (parsed)
  (complain (concatenate 'string (fault-about parsed) ": " (fault-detail parsed))))

(defvar *expander* nil)

(defun %expander ()
  (or *expander*
      (setf *expander*
            (handler-case
                (new #j:Function "b"
                     "const h=new DataView(b).getUint32(0,true);const head=JSON.parse(new TextDecoder().decode(new Uint8Array(b,4,h)));const base=(4+h+3)&~3;const out=new Array(head.length-1);for(let n=1;n<head.length;n++){const e=head[n],f=e.f,bl=e.b;for(const k in f){const v=f[k];if(v!==null&&typeof v==='object'&&v.$b!==undefined){const i=v.$b,at=base+bl[2*i];f[k]=new Uint8Array(b.slice(at,at+bl[2*i+1]));}}out[n-1]=f;}out.t=head[0];return out;")
              (error () :none)))))

(defun %deliver-batch (buffer)
  (let ((expander (%expander)))
    (if (eq expander :none)
        (complain "this browser refused the Function constructor, so a binary tick could not be read")
        (let ((frames (lisp-graphics/client/trace:span ("expand") (funcall expander buffer))))
          (when *before-batch* (funcall *before-batch* (oget frames "t")))
          (let ((*in-batch* t))
            (dotimes (i (oget frames "length"))
              (%dispatch (aget frames i))))))))

(defun %deliver (text)
  (%dispatch (#j:JSON:parse text)))

(defun %dispatch (parsed)
  (lisp-graphics/client/trace:span ((oget parsed "type")) (%dispatch-now parsed)))

(defun %dispatch-now (parsed)
  (let* ((type (frame-type parsed)))
    (cond ((absent-p type) (complain "a frame arrived with no type"))
          ((string= type "welcome") (%welcome parsed))
          ((string= type "fault") (%fault parsed))
          (t (let ((handler (oget *handler-at* type)))
               (if (not (eq handler #j:undefined))
                   (funcall handler parsed)
                   (say (concatenate 'string "nothing handles a frame of type "
                                     type))))))))

(defun connect ()
  (let ((socket (new #j:WebSocket (jsstring (url)))))
    (say (concatenate 'string "socket to " (url)))
    (setf *socket* socket
          (oget socket "binaryType") (jsstring "arraybuffer"))
    (setf (oget socket "onopen")
          (lambda (event)
            (declare (ignore event))
            (setf *connected* t)
            (say "socket open")))
    (setf (oget socket "onclose")
          (lambda (event)
            (declare (ignore event))
            (setf *connected* nil)
            (say "socket closed")
            (cond (*quiet* nil)
                  (*refused* (%refused-close))
                  (t (say "the server went away; this page reloads when it is back")
                     (%retry-later)))))
    (setf (oget socket "onmessage")
          (lambda (event)
            (let ((t0 ((oget #j:performance "now"))))
              (handler-case (let ((data (oget event "data")))
                              (lisp-graphics/client/trace:span ("message")
                                (if (eq (oget data "byteLength") #j:undefined)
                                    (%deliver data)
                                    (%deliver-batch data))))
                (error (e)
                  (complain (concatenate 'string "a frame threw: "
                                         (princ-to-string e)))))
              (setf *said* (+ *said* 1)
                    *said-ms* (+ *said-ms* (- ((oget #j:performance "now")) t0))))))
    socket))
