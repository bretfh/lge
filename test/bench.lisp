(require :asdf)
(asdf:load-system :bounce)
(asdf:load-system :flock)
(asdf:load-system :stage)
(asdf:load-system :orrery)
(load (merge-pathnames "live-harness.lisp" *load-truename*))

(defpackage #:lisp-graphics/test/bench
  (:use #:cl)
  (:local-nicknames (#:page #:lisp-graphics/test/live-harness)
                    (#:serve #:lisp-graphics/game/serve)
                    (#:sock #:lisp-graphics/serve/socket)
                    (#:meter #:lisp-graphics/serve/meter)
                    (#:jzon #:com.inuoe.jzon)
                    (#:wsd #:websocket-driver)))
(in-package #:lisp-graphics/test/bench)

(defvar *game* (make-instance 'flock:flock :check-client nil)
  "One game to tick. The bench measures the tick, and the tick is a method now,
so it needs something to dispatch on.")

(defparameter +counts+ '(300 1200 3000 6000 12000 25000))
(defparameter +ticks+ 60)
(defparameter +step+ (/ 1.0 60))

(defun ms (thunk times)
  "Milliseconds per call, averaged over TIMES."
  (let ((start (get-internal-real-time)))
    (dotimes (i times) (funcall thunk))
    (/ (* 1000.0 (- (get-internal-real-time) start))
       internal-time-units-per-second times)))

(defun bench-tick (n)
  (flock:spill n)
  (dotimes (i 5) (lisp-graphics/game/protocol:tick *game* +step+))
  (ms (lambda () (lisp-graphics/game/protocol:tick *game* +step+)) +ticks+))

(defun bench-ecs (n)
  (flock/boids:build n)
  (dotimes (i 5) (flock/boids:tick +step+))
  (ms (lambda () (flock/boids:tick +step+)) +ticks+))

(defun consed-by (thunk times)
  (sb-ext:gc :full t)
  (let ((before (sb-ext:get-bytes-consed)))
    (dotimes (i times) (funcall thunk))
    (- (sb-ext:get-bytes-consed) before)))

(defun bench-wire (n)
  (flock:spill n)
  (ms (lambda () (com.inuoe.jzon:stringify (flock::scene-frame))) 20))

;;; The connect cost: what one browser is sent between opening a socket and
;;; drawing something out of what arrived.
;;;
;;; This number did not exist anywhere before src/serve/meter.lisp, and its
;;; absence is why horror-lge carries two sincere delivery figures that disagree
;;; by a documented factor of sixteen. It is measured and not modelled: a real
;;; headless browser connects, is greeted, draws, and the server reads its own
;;; byte counter.
;;;
;;; The client is asked for ?readback, which is the mode that draws four frames,
;;; reads the framebuffer back and then CLOSES THE SOCKET. That close is the
;;; stop signal, and it is a better one than a clock: the tally is whatever it
;;; took to get one drawn frame onto that page and not a fixed slice of a
;;; session.
;;;
;;; What it counts is therefore the greeting AND every tick that broadcast while
;;; the browser was still booting its own lisp image, which is the honest answer
;;; to what a connection costs and is not the same as the size of the greeting.
;;; The per-type rows tell the two apart without deciding for the reader: a type
;;; that arrives once is a declaration, a type that arrives fifty times is the
;;; game talking to a page that could not yet draw.
;;;
;;; Ports 8900-8999 belong to this bench. The examples' own run.lisp files use
;;; 8080, 8090 and 8317, and one of those already running is exactly what must
;;; not be measured by accident.

(defparameter +examples+
  (list (list "bounce" 'bounce:bounce 8901 8951)
        (list "flock" 'flock:flock 8902 8952)
        (list "stage" 'stage:stage 8903 8953)
        (list "orrery" 'orrery:orrery 8904 8954))
  "Each example as its name, its game class, the port it is served on and the
port chrome is driven through.")

(defparameter +patience+ 40.0
  "Seconds to wait for a browser to draw before giving up on a row. A cold
swiftshader context and a JSCL image is a few seconds; forty is a hang.")

(defun snapshot (id)
  "What the meter holds for ID, read while it still holds it, as bytes, frames,
seconds and the per-type rows largest first.

Read here and not after the run. SOCK::%CLOSE calls *ON-LEAVE* and then
METER:FORGET, so a reader that waited for the close to finish would find the
counter already dropped -- and the elapsed seconds would be counted to whenever
the table was printed rather than to the frame that was drawn.

The tally is kept rather than the id, because %CLOSE forgets a client the moment
it has reported and the numbers are gone by the time anything asks."
  (let ((tally (meter:since id)))
    (and tally
         (list (meter:bytes-of id)
               (meter:frames-of id)
               (meter:elapsed-of id)
               (meter:kinds-of tally)))))

(defun drive (name class port debug)
  "Serve CLASS, drive a real browser at it, and answer what reached that browser
before it drew.

ONLY THE FIRST CLOSE IS THE ANSWER. websocket-driver fires :close again as the
process is torn down, and %CLOSE has already run METER:FORGET by then, so a
second snapshot is NIL and would overwrite a good reading with nothing."
  (let ((caught nil))
    (setf sock:*on-leave*
          (lambda (id)
            (unless caught (setf caught (snapshot id)))))
    (unwind-protect
         (progn
           (serve:start class :port port)
           (page:open-page (format nil "http://localhost:~a/?readback" port)
                           debug :seconds 0.1)
           (loop :repeat (round (/ +patience+ 0.1))
                 :until caught
                 :do (sleep 0.1))
           (unless caught
             (format *error-output* "~&; ~a never drew. the page said:~%" name)
             (dolist (line (page:said))
               (format *error-output* ";   ~a~%" line)))
           caught)
      (progn (page:close-page debug)
             (setf sock:*on-leave* nil)
             (serve:stop)))))

(defun connect-rows ()
  (loop :for (name class port debug) :in +examples+
        :collect (cons name (drive name class port debug))))

(defun print-connect (rows)
  (format t "~&~%  connect   frame type        bytes   frames     share~%")
  (format t "  --------------------------------------------------------~%")
  (dolist (row rows)
    (destructuring-bind (name . found) row
      (if (null found)
          (format t "  ~9a ~14a ~10a ~8a  did not draw~%" name "-" "-" "-")
          (destructuring-bind (bytes frames seconds kinds) found
            (dolist (kind kinds)
              (format t "  ~9a ~14a ~10:d ~8:d ~8,1f%~%"
                      name (first kind) (second kind) (third kind)
                      (if (plusp bytes)
                          (* 100.0 (/ (second kind) bytes))
                          0.0)))
            (format t "  ~9a ~14a ~10:d ~8:d   in ~,2fs~%"
                    name "TOTAL" bytes frames seconds)))))
  (format t "~%  connect is one real headless browser from its first frame to its~%")
  (format t "  first drawn one, counted by the server that sent them.~%")
  (format t "  share is of that connect and not of a whole session.~%")
  (format t "  the seconds include the browser booting its own lisp image, and~%")
  (format t "  every tick that broadcast while it did is in the rows: a type~%")
  (format t "  that is sent once is the greeting, a type sent scores of times is~%")
  (format t "  the game talking to a page that could not yet draw.~%~%"))

(defun main ()
  (flock::declare-program)
  (format t "~&~%  boids    structs ms   components ms   faster   ceiling Hz~%")
  (format t "  ---------------------------------------------------------~%")
  (dolist (n +counts+)
    (let* ((old (bench-tick n))
           (new (bench-ecs n)))
      (format t "  ~6d  ~11,2f  ~14,2f  ~6,1fx  ~11,1f~%"
              n old new (if (plusp new) (/ old new) 0.0)
              (if (plusp new) (/ 1000.0 new) 0.0))))
  (format t "~%  allocation over 60 component ticks at 12000: ~a bytes~%"
          (progn (flock/boids:build 12000)
                 (consed-by (lambda () (flock/boids:tick +step+)) 60)))
  (format t "~%  tick is the simulation alone, serial, one thread.~%")
  (format t "  wire is building and stringifying one scene frame.~%")
  (format t "  ceiling is what the tick alone would allow, ignoring everything else.~%~%"))

;;; The other path anybody pays for: a declaration re-evaluated at a REPL while
;;; a page is watching. A connect happens once and a redefinition happens all
;;; afternoon, and until this was measured the second one was a guess.
;;;
;;; No browser here. What is being counted is what the server put on a socket,
;;; which is the server's own number and the same whoever is reading it, and a
;;; headless chrome per row would buy nothing but forty seconds.

(defparameter +redefine-port+ 8905)
(defparameter +redefinitions+ 5)

(defun watcher (port)
  "A client that agrees about the schema, says it has drawn, and reads nothing.

It has to say READY: a client that cannot draw is not broadcast at, so a watcher
that stayed quiet would measure a redefinition costing nothing and be wrong in
the flattering direction."
  (let ((client (wsd:make-client (format nil "ws://localhost:~a/" port))))
    (wsd:on :message client
            (lambda (text)
              (let ((parsed (jzon:parse text)))
                (when (string= "welcome" (lisp-graphics/wire/frame:frame-type parsed))
                  (wsd:send client (jzon:stringify
                                    (lisp-graphics/wire/frame:build
                                     "hello"
                                     :schema (lisp-graphics/wire/frame:schema-hash))))
                  (wsd:send client (jzon:stringify
                                    (lisp-graphics/wire/frame:build "ready" :frames 1)))))))
    (wsd:start-connection client)
    client))

(defun texture-bytes (id)
  "Bytes and frames of type TEXTURE this client has been sent.

The per-type row and not the total, because the tick is running throughout and a
total would be a redefinition plus two seconds of a game drawing. The meter
counts by type for exactly this: two sessions with the same total can be paying
for opposite things."
  (let ((row (assoc "texture" (meter:kinds-of id) :test #'string=)))
    (if row (list (second row) (third row)) (list 0 0))))

(defun redefine-cost (on)
  "What +REDEFINITIONS+ evaluations of a DEFTEXTURE whose bytes did not change
put on the wire, to one client that has drawn, with the echo cache ON or off."
  (let ((was lisp-graphics/serve/echo:*on*)
        (client nil))
    (setf lisp-graphics/serve/echo:*on* on)
    (unwind-protect
         (progn
           (serve:start 'stage:stage :port +redefine-port+ :check-client nil)
           (setf client (watcher +redefine-port+))
           (loop :repeat 60
                 :until (and (sock:ids) (every #'sock:drawing-p (sock:ids)))
                 :do (sleep 0.05))
           (sleep 0.5)
           (let* ((id (first (sock:ids)))
                  (greeted (texture-bytes id)))
             (dotimes (i +redefinitions+)
               (stage::declare-texture)
               (sleep 0.2))
             (sleep 0.3)
             (let ((now (texture-bytes id)))
               (list (- (first now) (first greeted))
                     (- (second now) (second greeted))))))
      (progn (when client
               (handler-case (wsd:close-connection client) (error () nil)))
             (serve:stop)
             (setf lisp-graphics/serve/echo:*on* was)))))

(defun print-redefine ()
  (let* ((off (redefine-cost nil))
         (on (redefine-cost t)))
    (format t "~&~%  redefine  echo        bytes   frames~%")
    (format t "  ------------------------------------------~%")
    (format t "  ~9a ~4a ~11:d ~8:d~%" "texture" "off" (first off) (second off))
    (format t "  ~9a ~4a ~11:d ~8:d~%" "texture" "on" (first on) (second on))
    (format t "~%  ~d evaluations of one DEFTEXTURE whose bytes did not change,~%"
            +redefinitions+)
    (format t "  to one client that has already been greeted with it. texture~%")
    (format t "  frames only: the tick is running throughout and its own frames~%")
    (format t "  are not what this row is about.~%~%")))

;;; The connect rows are measured after the tick rows and never beside them.
;;; SERVE:START boots the actor system and pins a tick actor, and a bench that
;;; timed a serial loop with somebody else's flock ticking on another thread
;;; would be timing the machine's spare capacity.

(main)
(print-redefine)
(print-connect (connect-rows))
(sb-ext:exit :code 0)
