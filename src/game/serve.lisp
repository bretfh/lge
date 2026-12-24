(defpackage #:lisp-graphics/game/serve
  (:use #:cl #:lisp-graphics/game/protocol)
  (:import-from #:lisp-graphics/game/declare #:screen-pair #:moved)
  (:import-from #:lisp-graphics/game/looks #:acked #:note-look #:forget-acked #:acked-act #:note-act)
  (:import-from #:lisp-graphics/game/resend #:offer #:listen-for #:+listener+)
  (:import-from #:lisp-graphics/game/protocol #:*game*)
  (:shadow #:restart)
  (:local-nicknames (#:d #:lisp-graphics/data)
                    (#:phase #:lisp-graphics/run/phase)
                    (#:build #:lisp-graphics/build/client)
                    (#:fault #:lisp-graphics/run/fault)
                    (#:actors #:lisp-graphics/run/actors)
                    (#:sock #:lisp-graphics/serve/socket)
                    (#:asset #:lisp-graphics/serve/asset)
                    (#:registry #:lisp-graphics/gl/registry)
                    (#:program #:lisp-graphics/gl/program)
                    (#:picture #:lisp-graphics/gl/texture)
                    (#:geometry #:lisp-graphics/gl/mesh)
                    (#:pass #:lisp-graphics/gl/pass)
                    (#:shader #:lisp-graphics/gl/shader)
                    (#:widgets #:lisp-graphics/ui/screen)
                    (#:sound #:lisp-graphics/audio/sound)
                    (#:emitter #:lisp-graphics/audio/emitter)
                    (#:space #:lisp-graphics/audio/space)
                    (#:mix #:lisp-graphics/audio/mix)
                    (#:keymap #:lisp-graphics/game/keymap)
                    (#:wire-graph #:lisp-graphics/wire/render)
                    (#:wire-shaders #:lisp-graphics/wire/shaders)
                    (#:wire-mesh #:lisp-graphics/wire/mesh)
                    (#:wire-texture #:lisp-graphics/wire/texture)
                    (#:wire-sound #:lisp-graphics/wire/sound)
                    (#:wire-space #:lisp-graphics/wire/space)
                    (#:wire-keymap #:lisp-graphics/wire/keymap)
                    (#:wire-uniforms #:lisp-graphics/wire/uniforms)
                    (#:wire-view #:lisp-graphics/wire/view)
                    (#:shake #:lisp-graphics/wire/handshake)
                    (#:frame #:lisp-graphics/wire/frame)
                    (#:jzon #:com.inuoe.jzon))
  (:documentation "Starting, stopping, greeting and resending: everything that is
the same in every game.

THE ORDER A CLIENT CAN ACCEPT DECLARATIONS IN IS THE ENGINE'S TO KNOW. It is a
partial order and it is not obvious -- programs before the graph because a pass
names one, textures before the graph because a pass binds one, the graph before
meshes and draws because both name a layout the graph carries -- and every
example in this tree reconstructed it by hand out of a ten line docstring. The
receiving side reports a frame that arrives early and drops it, so getting it
wrong is a correct complaint about an ordering the author should never have been
holding.

A REDEFINITION RESENDS BY ITSELF. Every registry announces a change and this file
listens once, for the whole engine, so a game writes no callback and keeps no
list of its own class names. The listener sends the declaration that changed and
not the whole world, except where the frame is already whole: the graph frame
carries layouts, targets and passes together, so any of the three resends it.")
  (:export #:start #:stop #:restart #:current #:resend #:*game* #:acked #:acked-act))
(in-package #:lisp-graphics/game/serve)

(defun %send-owned (id &optional force)
  "What the client called ID alone holds: its own keymap, its own emitters, and
its screens packed with the shared ones.

AFTER DECLARED, which sent everybody's. The keymap frame lands in the one slot a
client has for one, so a client with no map of their own is offered the bytes
the greeting just sent and the echo drops them; the same goes for a screen pack
with nothing owned in it."
  (sock:send-to id (keymap:frame id) :key wire-keymap:+keymap-key+ :force force)
  (dolist (pair (emitter:frames id))
    (sock:send-to id (cdr pair) :key (car pair) :force force))
  (dolist (frame (widgets:frames id))
    (let ((pair (screen-pair frame)))
      (sock:send-to id (cdr pair) :key (car pair) :force force))))

(defmethod greet ((game game) id)
  (dolist (pair (declared game))
    (sock:send-to id (cdr pair) :key (car pair)))
  (%send-owned id))

(defun resend (&optional (game *game*))
  "Send every declaration to everyone, in order.

The blunt instrument, and the one to reach for from a REPL after changing several
things at once. A single redefinition does not need it: the registry listener
sends the one frame that moved.

FORCED, WHICH IS WHAT MAKES IT BLUNT. Everything else the engine sends is dropped
when the client is already holding those bytes. This is the call an author
reaches for when they doubt exactly that -- when a page has been left open
through a restart, or a frame was written to a socket and never handled -- and a
blunt instrument that quietly sent nothing would be no instrument. Forced rather
than unkeyed, because a forced send is still remembered: the world goes out
whole, and the tick behind it is compared against what actually landed rather
than against what the client held before."
  (when (and game sock:*server*)
    (dolist (pair (declared game))
      (sock:broadcast (cdr pair) :key (car pair) :force t))
    (dolist (id (sock:ids))
      (when (sock:drawing-p id) (%send-owned id t)))
    t))

(defparameter +inbound+ '("look" "act")
  "The frames a client builds that the engine knows about.

A game answers all of them through one ACT method and dispatches on the type
itself, rather than registering a socket handler per verb. A game with a verb of
its own still calls SOCK:ON directly; this is the floor and not a ceiling.")

(defun %serve (game)
  "Hang the greet and the inbound frames off the socket, then open it.

Both go through the generic and not through a closure over a method, so
redefining GREET or ACT at the REPL reaches the next client and the next frame.

THE ASSET ROUTE IS TAKEN HERE AND NOT LEFT TO THE GAME. A declaration over
LISP-GRAPHICS/GL/BULK:*LIMIT* octets sends a URL instead of its bytes whatever the game
did, so a game that had to remember to serve them would be a game whose big
textures 404 until it did.

NOT :CHECK-CLIENT HERE. START has already asked, before it built anything and
where the answer could still offer a restart. SOCK:START keeps the parameter
for whoever calls it without a game."
  (asset:serve)
  (setf sock:*on-join*
        (lambda (id) (fault:attempt (lambda () (greet game id)) "greeting")))
  (dolist (type +inbound+)
    (sock:on type
             (lambda (id frame)
               (when (string= type "look") (note-look id frame))
               (when (string= type "act") (note-act id frame))
               (fault:attempt (lambda () (lisp-graphics/core:dispatch game (list :client id frame))) "a client frame"))))
  (sock:start :port (port-of game) :address (address-of game) :check-client nil))

(defvar *held* (make-hash-table :test 'equal))
(defvar *seq* 0)
(defparameter +anchor+ internal-time-units-per-second)

(defun %shading (game)
  "Every pass's uniform values, as the game says where to find them.

ONE FRAME PER OBJECT PER TICK, WHATEVER READS IT. Every client is asked where
each pass's uniforms come from; the passes that answer the same object share one
frame under one key named by that set of passes, built and stringified once per
distinct object per tick and compared per client. Four passes reading the world
used to be the world's block four times whenever a light moved.

Silent when a game declares none, which is most of them: the engine's own five
uniforms cover a game that only needs a camera and a clock.

KEYED BY PASS, WHICH IS WHERE THEY LAND. This goes out on every tick whether a
slot moved or not -- that is the point of it, since it means SETF on a shader
entity's slot from a REPL is visible on the next frame with no verb to remember
-- and a game whose fog colour was set once and left otherwise pays for that
convenience sixty times a second forever. Built every tick either way, because
building the frame is how the engine finds out whether the slot moved."
  (let ((built '()) (ids (sock:ids)))
    (maphash (lambda (k v) (declare (ignore v)) (unless (member (car k) ids :test #'equal) (remhash k *held*)))
             *held*)
    (dolist (id ids)
      (when (sock:drawing-p id)
        (dolist (group (%by-object (shading-for game id)))
          (let* ((had (assoc group built :test (lambda (a b)
                                                 (and (eq (car a) (car b))
                                                      (equal (cdr a) (cdr b))))))
                 (made (if had
                           (cdr had)
                           (let* ((two (fault:attempt
                                        (lambda ()
                                          (multiple-value-list
                                           (shader:uniforms-frame (cdr group)
                                                                  (car group))))
                                        "an object's uniforms"))
                                  (made (and two (%made (first two) (second two)))))
                             (push (cons group made) built)
                             made))))
            (when made
              (sock:send-text-to id (second made)
                                 :key (wire-uniforms:rows-key (cdr group)))
              (%send-values id (cdr group) made))))))))

(defun %octets (frame name)
  (let ((raw (gethash name frame)))
    (cond ((null raw) #())
          ((lisp-graphics/wire/blob:raw-p raw) (lisp-graphics/wire/blob:raw-octets raw))
          (t raw))))

(defvar *encoded-rows* (make-hash-table :test 'eq :weakness :key))
(defun %made (frame rows)
  (setf (gethash "seq" frame) (incf *seq*))
  (list frame (or (gethash rows *encoded-rows*)
                  (setf (gethash rows *encoded-rows*) (jzon:stringify rows)))
        nil (%octets frame "floats") (%octets frame "ints")))

(defun %single (octets j)
  (let ((bits (logior (aref octets j) (ash (aref octets (+ j 1)) 8)
                      (ash (aref octets (+ j 2)) 16) (ash (aref octets (+ j 3)) 24))))
    (sb-kernel:make-single-float (if (logbitp 31 bits) (- bits (ash 1 32)) bits))))

(defun %same-at (old new j)
  (and (= (aref old j) (aref new j))
       (= (aref old (+ j 1)) (aref new (+ j 1)))
       (= (aref old (+ j 2)) (aref new (+ j 2)))
       (= (aref old (+ j 3)) (aref new (+ j 3)))))

(defun %changed (old new)
  (let ((runs '()) (floats '()) (moved 0))
    (dotimes (i (floor (length new) 4))
      (unless (%same-at old new (* 4 i))
        (incf moved)
        (if (and runs (= (+ (car (first runs)) (cdr (first runs))) i))
            (incf (cdr (first runs)))
            (push (cons i 1) runs))
        (push (%single new (* 4 i)) floats)))
    (values moved
            (loop :for (from . n) :in (reverse runs) :collect from :collect n)
            (nreverse floats))))

(defun %send-values (id passes made)
  (destructuring-bind (frame rows text floats ints) made
    (declare (ignore rows text))
    (let* ((key (cons id (wire-uniforms:uniforms-key passes)))
           (base (gethash key *held*)))
      (multiple-value-bind (moved at changed)
          (if (and base (= (length (second base)) (length floats)))
              (%changed (second base) floats)
              (values most-positive-fixnum nil nil))
        (if (or (> (* 4 moved) (floor (length floats) 4))
                (and (plusp moved) (> (- (get-internal-real-time) (fourth base)) +anchor+)))
            (progn
              (setf (gethash key *held*) (list (gethash "seq" frame) floats ints (get-internal-real-time)))
              (lisp-graphics/serve/batch:send-batch id (list (cons (wire-uniforms:uniforms-key passes) frame))))
            (when (or (plusp moved) (not (equalp (third base) ints)))
              (let* ((seq (incf *seq*))
                     (patch (wire-uniforms:patch :seq seq :base (first base)
                                                 :at (coerce at (quote vector))
                                                 :floats (coerce changed (quote vector)))))
                (unless (equalp (third base) ints) (setf (gethash "ints" patch) (gethash "ints" frame)))
                (setf (gethash key *held*) (list seq floats ints (fourth base)))
                (lisp-graphics/serve/batch:send-batch id (list (cons (wire-uniforms:patch-key passes) patch))))))))))

(defun %text (made)
  (or (third made) (setf (third made) (jzon:stringify (first made)))))

(defun %by-object (pairs)
  "PAIRS of (pass . object) as (object . passes), one entry per object in the
order it was first named, the passes in the order they named it."
  (let ((groups '()))
    (dolist (pair pairs (nreverse groups))
      (let ((group (assoc (cdr pair) groups)))
        (if group
            (setf (cdr group) (append (cdr group) (list (car pair))))
            (push (cons (cdr pair) (list (car pair))) groups))))))

(defmethod sock:release-client-state :after (id)
  "Release viewer input and UI state at disconnect, even when the scene is paused."
  (forget-acked id)
  (widgets:forget-owner id))

(defun %step (game seconds)
  "The game's tick, and then whatever its shaders are holding.

After and not before: a tick that moves a fog colour should have the frame carry
where it moved to, not where it was."
  (lisp-graphics/run/trace:span ("tick")
    (sock:sweep-idle)
    (lisp-graphics/serve/asset::sweep-retired)
    (let ((lisp-graphics/serve/batch:*stamp* (lisp-graphics/serve/batch:clock)))
      (lisp-graphics/core:drive game :seconds seconds))))

(defmethod lisp-graphics/core:render ((game game) (host network-host))
  (lisp-graphics/run/trace:span ("shading") (%shading game))
  (lisp-graphics/serve/batch:flush-pending))

(defun %tick (game)
  "Register the tick, calling the generic rather than closing over a function.

THIS IS THE LIVENESS OF EVERY GAME'S OWN CODE. REPEAT calls what it is handed on
every firing, so a closure over #'TICK would hold the method as it was when START
ran and a redefinition would change nothing. Calling TICK through the generic
means C-c C-c on a method is in effect on the next frame, with nothing to
re-register."
  (actors:repeat (/ 1.0 (rate-of game))
                 (lambda (seconds) (%step game seconds))
                 :as :lisp-graphics-game
                 :what (format nil "~a's tick" (name-of game))))

(defun start (class &rest initargs &key port rate &allow-other-keys)
  "Make an instance of CLASS, set it up, and serve it.

Answers the game. Starting when one is already running stops it first, because a
REPL calls this twice by accident and the alternative is two ticks broadcasting
into one socket.

THE BUNDLE IS CHECKED FIRST, AND THE TWO REASONS ARE BOTH THE HANDLER-CASE
BELOW. It was checked from SOCK:START, which is inside it -- and
HANDLER-CASE UNWINDS BEFORE IT HANDLES, so every restart
BUILD:ASSERT-CURRENT offers was gone by the time the debugger opened. What
you got was a bare SIMPLE-ERROR at toplevel whose only cure was killing
the image, and the restart that rebuilds the client could not be reached
from it no matter what that function offered.

AND IT IS BEFORE SETUP RATHER THAN AFTER IT. The check is three calls to
FILE-WRITE-DATE; SETUP is a world. Asking the cheap question second meant
horror-v2 built a 644,000 triangle compound, flooded a nav lattice, and
then refused to serve any of it because of a timestamp."
  (declare (ignore port rate))
  (when *game* (stop))
  (let ((game (apply #'make-instance class initargs)))
    (when (check-client-p game) (build:assert-current))
    (phase:with-phase ("~a: setting up" (name-of game))
      (lisp-graphics/core:mount game (host-of game)))
    (handler-case
        (progn (actors:boot)
               (listen-for (lambda () *game*))
               (setf *game* game)
               (%serve game)
               (%tick game)
               (setf (startedp game) t))
      (error (c)
        (setf *game* nil)
        (fault:report c "starting the game")
        (stop game)
        (error c)))
    (format t "~&; ~a on http://localhost:~d~%" (name-of game) (port-of game))
    game))

(defun stop (&optional (game *game*))
  "Take it all down, and take all of it down even if a step throws.

EVERY STEP RUNS. A stop that gives up halfway leaves the actor system holding a
wheel thread and a pinned tick actor, and the next START would then be starting
beside them rather than instead of them."
  (when game
    (fault:attempt (lambda () (lisp-graphics/core:unmount game)) "tearing the game down"))
  (fault:attempt (lambda () (actors:cancel :lisp-graphics-game)) "cancelling the tick")
  (fault:attempt (lambda () (registry:unwatch +listener+)) "unwatching")
  (fault:attempt (lambda () (asset:unserve)) "giving back the asset route")
  (fault:attempt (lambda () (sock:stop)) "stopping the socket")
  (fault:attempt (lambda () (actors:leave)) "leaving the actor system")
  (when game (setf (startedp game) nil))
  (setf *game* nil)
  t)

(defun restart (&optional (class (and *game* (type-of *game*))) &rest initargs)
  "Stop and start again, keeping the port and rate unless told otherwise.

What a REPL wants after changing something the protocol cannot make live: the
rate, which the wheel is asked for once, or a SETUP that must run from nothing."
  (let ((port (and *game* (port-of *game*)))
        (rate (and *game* (rate-of *game*))))
    (unless class
      (error "nothing is running and no class was named, so there is nothing ~
              to restart"))
    (stop)
    (apply #'start class (append initargs
                                 (when port (list :port port))
                                 (when rate (list :rate rate))))))
