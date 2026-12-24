(require :asdf)
(asdf:load-system :lisp-graphics/browser)

(defpackage #:lisp-graphics/test/repl
  (:use #:cl)
  (:local-nicknames (#:d #:lisp-graphics/data)
                    (#:frame #:lisp-graphics/wire/frame)
                    (#:wire #:lisp-graphics/wire/repl)
                    (#:repl #:lisp-graphics/game/repl)
                    (#:relay #:lisp-graphics/serve/relay)
                    (#:sock #:lisp-graphics/serve/socket)
                    (#:jzon #:com.inuoe.jzon)
                    (#:wsd #:websocket-driver)))
(in-package #:lisp-graphics/test/repl)

(defvar *checks* 0)
(defvar *failures* 0)

(defparameter +http+ (+ 8600 (random 40)))
(defparameter +tcp+ (+ 8650 (random 40)))

(defun fail (fmt &rest args)
  (incf *failures*)
  (format *error-output* "~&FAIL  ~?~%" fmt args))

(defmacro check (name form)
  `(progn (incf *checks*)
          (handler-case (unless ,form (fail "~a" ,name))
            (error (e) (fail "~a~%      ~a" ,name e)))))

(defun seconds-of (thunk)
  (let ((began (get-internal-real-time)))
    (funcall thunk)
    (/ (float (- (get-internal-real-time) began) 1.0)
       internal-time-units-per-second)))

(defvar *jscl-read* nil
  "JSCL's own reader, running in this image.

The cross-compiler is JSCL's source compiled into SBCL, so the function the
browser will read a form with is callable here, against the same source the
bundle was built from. Standing in for it with SBCL's reader would test that
SBCL can read what SBCL printed, which is not the question: JSCL knows three
character names, no ratios, and upcases every unescaped token, and each of those
is a way for a form to arrive meaning something else.")

(defun jscl-reader ()
  (handler-case (progn (lisp-graphics/build/jscl::ensure-loaded)
                       (find-symbol "LS-READ" "JSCL-XC"))
    (error () nil)))

(defun reads-back (text)
  "TEXT as the browser's reader would read it, in a package it has."
  (let ((*package* (find-package "COMMON-LISP-USER")))
    (if *jscl-read*
        (funcall *jscl-read* (make-string-input-stream text))
        (read-from-string text))))

(defun %heard (client seen answer bad mute delay ready text)
  (let* ((parsed (jzon:parse text))
         (type (frame:frame-type parsed)))
    (cond ((equal type "welcome")
           (wsd:send client
                     (jzon:stringify
                      (frame:build "hello" :schema (frame:schema-hash))))
           (when ready
             (wsd:send client (jzon:stringify (frame:build "ready" :frames 1)))))
          ((equal type "evaluate")
           (let ((id (frame:read-of "evaluate" "id" parsed))
                 (form (frame:read-of "evaluate" "form" parsed)))
             (d:swap! seen (lambda (all) (append all (list form))))
             (unless mute
               (when (plusp delay) (sleep delay))
               (wsd:send client
                         (jzon:stringify
                          (frame:build "said" :id id
                                              :value (funcall answer form)
                                              :bad bad)))))))))

(defun as-browser (&key (answer #'identity) bad mute (delay 0.0) (ready t))
  "A page, as far as the server can tell: it answers the handshake, and it
answers EVALUATE with SAID built out of the registry the way the browser builds
one. Answers the socket and a box of every form it was sent."
  (let* ((before (sock:ids))
         (seen (d:box '()))
         (client (wsd:make-client (format nil "ws://localhost:~a/" +http+))))
    (wsd:on :message client
            (lambda (text) (%heard client seen answer bad mute delay ready text)))
    (wsd:start-connection client)
    (loop repeat 200
          for id = (first (set-difference (sock:ids) before :test #'equal))
          when (and id (or (not ready) (sock:drawing-p id))) return (values client seen)
          do (sleep .01)
          finally (wsd:close-connection client)
                  (error "REPL peer did not finish startup"))))

(defun bye (client)
  (handler-case (wsd:close-connection client) (error () nil))
  (sleep 0.3))

(defun report-and-exit ()
  (format t "~&~d checks, ~d failures~%" *checks* *failures*)
  (sb-ext:exit :code (if (plusp *failures*) 1 0)))

(check "the frames are declared, one each way"
       (and (frame:frame-declared-p "evaluate")
            (frame:frame-declared-p "said")))

(check "the server builds evaluate and reads said, and not the other way"
       (and (fboundp 'wire:evaluate)
            (fboundp 'wire:said-id)
            (not (fboundp 'wire:said))
            (not (fboundp 'wire:evaluate-id))))

(check "an evaluate frame carries the id and the form as text"
       (let ((f (wire:evaluate :id 7 :form "(+ 1 2)")))
         (and (equal "evaluate" (frame:frame-type f))
              (eql 7 (frame:read-of "evaluate" "id" f))
              (equal "(+ 1 2)" (frame:read-of "evaluate" "form" f)))))

(check "a said frame built the way the browser builds one reads back here"
       (let ((f (frame:build "said" :id 9 :value "3" :bad nil)))
         (and (eql 9 (wire:said-id f))
              (equal "3" (wire:said-value f))
              (null (wire:said-bad f)))))

(check "bad is carried and is not lost by being false"
       (and (eq t (wire:said-bad (frame:build "said" :id 1 :value "x" :bad t)))
            (null (wire:said-bad (frame:build "said" :id 1 :value "x" :bad nil)))))

(check "an id arriving as a double is read as the integer it was"
       (let ((raw (make-hash-table :test 'equal)))
         (setf (gethash "type" raw) "said"
               (gethash "id" raw) 12.0d0
               (gethash "value" raw) "v")
         (eql 12 (wire:said-id raw))))

(setf *jscl-read* (jscl-reader))

(format t "~&; reading forms back with ~a~%"
        (if *jscl-read* "jscl's own reader" "SBCL's reader, jscl being absent"))

(check "jscl's own reader is the one doing the reading" (and *jscl-read* t))

(defparameter +sample+ '(list "a string" :key -1.5 (list 1.0 (progn "deep" :two)))
  "A string, a keyword, a negative float and a nested list, which are the four
things PRINC-TO-STRING would have got wrong or nearly wrong.")

(check "what the printer prints, the browser's reader reads back unchanged"
       (equal +sample+ (reads-back (repl:printed +sample+))))

(check "a string stays a string and does not arrive as bare characters"
       (let ((text (repl:printed '("a string"))))
         (and (search "\"a string\"" text)
              (stringp (first (reads-back text))))))

(check "a character survives, which readable printing would have broken"
       (let ((back (reads-back (repl:printed '(#\a #\Space #\Newline)))))
         (equal '(#\a #\Space #\Newline) back)))

(check "a symbol goes out qualified, so the browser cannot intern it elsewhere"
       (let ((text (repl:printed '(lisp-graphics/wire/repl:said-id))))
         (and (search "lisp-graphics/wire/repl:said-id" text) t)))

(check "a cl symbol goes out unqualified and reads as itself"
       (and (equal "(list 1 2)" (repl:printed '(list 1 2)))
            (eq 'list (first (reads-back (repl:printed '(list 1 2)))))))

(check "a ratio is refused here rather than arriving as a symbol"
       (handler-case (progn (repl:printed '(list 1/3)) nil)
         (error () t)))

(check "something with no read syntax is refused by name"
       (handler-case (progn (repl:printed (list (make-hash-table))) nil)
         (error (e) (search "HASH-TABLE" (princ-to-string e) :test #'char-equal))))

(check "nothing is evaluated on the way out"
       (equal "(error \"no\")" (repl:printed '(error "no"))))

(sock:start :port +http+ :check-client nil)

(unwind-protect
     (progn

(check "asking with nobody connected answers at once rather than waiting"
       (let ((repl:*patience* 2.0) (answer nil))
         (let ((took (seconds-of (lambda () (setf answer (repl:ask "(+ 1 2)"))))))
           (and (eq :silence answer) (< took 0.5)))))

(check "a connected page still loading its first frame cannot receive a broadcast"
       (let ((client (as-browser :ready nil)) (repl:*patience* 2.0))
         (unwind-protect
              (< (seconds-of (lambda () (assert (eq :silence (repl:ask "(+ 1 2)"))))) 0.5)
           (bye client))))

(check "! sends the form it was handed and answers what came back"
       (multiple-value-bind (client seen)
           (as-browser :answer (lambda (form) (concatenate 'string "<" form ">")))
         (multiple-value-bind (value all) (repl:! (+ 1 2))
           (bye client)
           (and (equal '("(+ 1 2)") (d:held seen))
                (equal "<(+ 1 2)>" value)
                (= 1 (length all))
                (null (third (first all)))))))

(check "the form the browser gets is the form that was typed, not its value"
       (multiple-value-bind (client seen) (as-browser)
         (repl:! (list "a string" :key -1.5))
         (bye client)
         (equal '("(list \"a string\" :key -1.5)") (d:held seen))))

(check "a bad answer comes back saying it is bad, and does not throw here"
       (multiple-value-bind (client seen) (as-browser :answer (lambda (f)
                                                               (declare (ignore f))
                                                               "the roof is on fire")
                                                      :bad t)
         (declare (ignore seen))
         (multiple-value-bind (value all) (repl:! (this-is-fine))
           (bye client)
           (and (equal "the roof is on fire" value)
                (eq t (third (first all)))))))

(check "several clients each answer, and the first one back is the first value"
       (let ((one (as-browser :answer (lambda (f) (declare (ignore f)) "from one")))
             (two (as-browser :answer (lambda (f) (declare (ignore f)) "from two"))))
         (multiple-value-bind (value all) (repl:! (+ 1 2))
           (bye one)
           (bye two)
           (and (= 2 (length all))
                (member value '("from one" "from two") :test #'equal)
                (= 2 (length (remove-duplicates (mapcar #'first all) :test #'equal)))
                t))))

(check "a client that never answers times out rather than hanging"
       (let ((client (as-browser :mute t))
             (repl:*patience* 0.3)
             (answer :not-run))
         (let ((took (seconds-of (lambda () (setf answer (repl:ask "(+ 1 2)"))))))
           (bye client)
           (and (eq :silence answer) (< 0.25 took 1.5)))))

(check "an answer nobody is waiting for is dropped rather than kept"
       (null (repl::%said "nobody" (frame:build "said" :id 999999 :value "v"))))

(check "a late answer is not read as the next question's"
       (let ((client (as-browser :delay 0.6
                                 :answer (lambda (f) (declare (ignore f)) "late")))
             (repl:*patience* 0.2))
         (let ((first-ask (repl:ask "(one)")))
           (let ((second-ask (repl:ask "(two)")))
             (sleep 1.0)
             (bye client)
             (and (eq :silence first-ask) (eq :silence second-ask))))))

(check "every question goes out under an id of its own"
       (let ((a (repl:tell "(a)"))
             (b (repl:tell "(b)")))
         (and (integerp a) (integerp b) (/= a b))))

(check "the relay is not running and nothing has taken its route"
       (and (not (relay:running-p))
            (not (member #'relay:route sock:*extra-routes*))))

(multiple-value-bind (client seen) (as-browser)

  (relay:start :port +tcp+)
  (sleep 0.5)

  (check "starting the relay tells a page that is already open to dial it"
         (and (member "(lisp-graphics/client/slynk:connect)" (d:held seen) :test #'equal) t))

  (check "a plain get on the relay's path says it is up"
         (let ((answer (relay:route '(:remote-addr "127.0.0.1") "/slynk")))
           (and (consp answer) (eql 200 (first answer)))))

  (check "and says nothing at all about any other path"
         (and (null (relay:route '(:remote-addr "127.0.0.1") "/"))
              (null (relay:route '(:remote-addr "127.0.0.1") "/client.js"))))

  (check "the loopback refusal is in front of the question as well as the socket"
         (let ((answer (relay:route '(:remote-addr "10.0.0.4") "/slynk")))
           (and (consp answer) (eql 403 (first answer)))))

  (relay:stop)
  (sleep 0.5)

  (check "stopping it tells the same page to let go"
         (and (member "(lisp-graphics/client/slynk:drop)" (d:held seen) :test #'equal) t))

  (check "and the route goes back to whoever wants it"
         (not (member #'relay:route sock:*extra-routes*)))

  (bye client))

       nil)
  (progn (handler-case (relay:stop) (error () nil))
         (sock:stop)))

(report-and-exit)
