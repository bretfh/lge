(defpackage #:lisp-graphics/build/client
  (:use #:cl)
  (:local-nicknames (#:fault #:lisp-graphics/run/fault))
  (:documentation "What the browser gets, and whether what it got is current.

*CLIENT-FILES* is the authority on which sources the cross-compiler reads, and
therefore on which sources are bound by what JSCL can compile rather than by
what SBCL can. test/check.lisp reads this list to know which files to hold to
the shorter rules; nothing guesses from a directory name.

The order is a load order. A file naming another file's package must come after
the file that defines it, and JSCL will not tell you which one you got wrong.")
  (:export #:*client-files* #:*root* #:root #:client-file #:output-path
           #:stale-sources #:assert-current #:*engine* #:*game-files* #:sources))
(in-package #:lisp-graphics/build/client)

(defvar *root* (asdf:system-source-directory :lisp-graphics)
  "The tree the client is built from: the system's own directory, taken when this
file loads so a saved image keeps it. A game sets it to its own.")

(defvar *client-files*
  '("src/shared/scalar"
    "src/shared/rnd"
    "src/shared/math"
    "src/shared/look"
    "src/shared/mix"
    "src/wire/frame"
    "src/wire/handshake"
    "src/wire/probe"
    "src/wire/shaders"
    "src/wire/scene"
    "src/wire/mesh"
    "src/wire/render"
    "src/wire/view"
    "src/wire/pointer"
    "src/wire/pose"
    "src/client/js"
    "src/client/kernel"
    "src/client/loading"
    "src/client/asset"
    "src/client/trace"
    "src/client/net"
    "src/client/probe"
    "src/wire/trace"
    "src/client/tracing"
    "src/client/gl"
    "src/client/sprite"
    "src/client/state"
    "src/client/mesh"
    "src/wire/texture"
    "src/client/texture"
    "src/client/target"
    "src/client/snapshot"
    "src/wire/uniforms"
    "src/client/uniforms"
    "src/wire/sound"
    "src/wire/space"
    "src/audio/throttle"
    "src/client/audio"
    "src/client/ear"
    "src/client/play"
    "src/client/emitter"
    "src/client/space"
    "src/wire/keymap"
    "src/client/view"
    "src/client/blend"
    "src/client/skin"
    "src/client/keys"
    "src/client/lock"
    "src/client/input"
    "src/wire/carry"
    "src/client/carry"
    "src/client/bind"
    "src/client/render"
    "src/wire/mouse"
    "src/client/mouse"
    "src/client/instances"
    "src/client/arrive"
    "src/client/readback"
    "src/wire/page"
    "src/client/page"
    "src/client/pen"
    "src/client/dom"
    "src/wire/touch"
    "src/client/touch"
    "src/client/keep"
    "src/client/run"
    "src/wire/repl"
    "src/client/slynk")
  "In load order, relative to *ROOT*, without the type.")

(defvar *engine* (asdf:system-source-directory :lisp-graphics))

(defvar *game-files* '())

(defun root () *root*)

(defun client-file (name)
  (merge-pathnames (concatenate 'string name ".lisp") *engine*))

(defun sources ()
  (let* ((engine (mapcar #'client-file *client-files*))
         (run (client-file "src/client/run"))
         (at (position run engine :test #'equal)))
    (append (subseq engine 0 at)
            (mapcar #'pathname *game-files*)
            (subseq engine at))))

(defun output-path ()
  (merge-pathnames "static/client.js" (root)))

(defun stale-sources ()
  "Client sources written since the bundle was built.

A client compiled against an older frame shape reads a key the server no longer
sends, throws inside a handler, and leaves a screen that looks exactly like a
broken renderer. The schema hash catches a shape that changed; this catches a
bundle nobody rebuilt at all, which is the commoner mistake and is entirely
mechanical to notice."
  (let* ((out (output-path))
         (built (and (probe-file out) (file-write-date out))))
    (if (null built)
        (sources)
        (remove-if-not (lambda (f)
                         (let ((w (and (probe-file f) (file-write-date f))))
                           (and w (> w built))))
                       (sources)))))

(defun %rebuilder ()
  "LISP-GRAPHICS/BUILD/JSCL:COMPILE-CLIENT, but only if this image could actually run it.

LOOKED UP AND NOT NAMED because this file is loaded before that one, so the
cross-compiler's package does not exist when this is compiled.

AND THE FUNCTION BEING THERE IS NOT THE QUESTION. It is part of the engine, so
it is fbound in every image that loaded the engine -- including horror-v2, whose
manifest.scm deliberately carries no jscl at all: \"NO JSCL. This system declares
no client files: the renderer is lisp-graphics's, built once in that tree.\" Offering a
restart on the strength of the symbol existing is offering to rebuild the client
in an image with no cross-compiler on disk, which lands in a second debugger one
frame down complaining that jscl.lisp does not exist. What has to be true is that
jscl.lisp is where HOME looks -- and HOME itself signals when there is neither
JSCL_HOME nor GUIX_ENVIRONMENT, so even asking has to be guarded."
  (let* ((pkg (find-package "LISP-GRAPHICS/BUILD/JSCL"))
         (fn (and pkg (let ((sym (find-symbol "COMPILE-CLIENT" pkg)))
                        (and sym (fboundp sym) (fdefinition sym)))))
         (home (and pkg (let ((sym (find-symbol "HOME" pkg)))
                          (and sym (fboundp sym) sym)))))
    (and fn home
         (ignore-errors (probe-file (merge-pathnames "jscl.lisp" (funcall home))))
         fn)))

(defun assert-current ()
  "Refuse a bundle older than the sources it was built from, and say what to do.

IT USED TO JUST THROW, and a throw is most of the way to useless here: the only
thing anybody does about this error is rebuild the bundle. Where that is possible
it is a restart; where it is not -- a game whose image carries no cross-compiler
-- the message carries the command instead of leaving it to be remembered.

THE CHECK HAS TO HAPPEN BEFORE ANYTHING IS STARTED, and that is LISP-GRAPHICS/GAME/SERVE's
business rather than this function's, but it is the reason this offers restarts at
all: START used to reach here through SOCK:START, from inside a HANDLER-CASE, and
HANDLER-CASE UNWINDS BEFORE IT HANDLES. Every restart offered below was gone
before the debugger opened, and what arrived was a bare error at toplevel.

AND IT RECHECKS RATHER THAN ASSUMING. A rebuild that fails to move the bundle
comes back round to the same error instead of starting a server against the stale
client it was just told not to serve.

SERVE-IT-ANYWAY IS A REAL ANSWER AND IS DELIBERATELY SECOND. A change confined to
#-JSCL-TARGET cannot alter the emitted bundle, and a timestamp cannot tell that
from a frame shape that moved. The schema hash still guards the shape; this only
guards the clock."
  (loop
    (let ((stale (stale-sources))
          (rebuild (%rebuilder)))
      (unless stale (return t))
      (restart-case
          (error "static/client.js was built before ~{~a~^, ~}. The compiled ~
                  client and the server have to come from the same sources.~@[~%~a~]"
                 (mapcar #'file-namestring stale)
                 (unless rebuild
                   (format nil "There is no cross-compiler in this image -- no ~
                                jscl.lisp where LISP-GRAPHICS/BUILD/JSCL:HOME looks -- so ~
                                the bundle is built in the engine's own tree:~%~
                                ~4@Tmake -C ~a client"
                           (namestring (root)))))
        (rebuild-client ()
          :report "Cross-compile the client now, then carry on (minutes, if jscl is cold)."
          :test (lambda (c) (declare (ignore c)) (and rebuild t))
          (funcall rebuild))
        (serve-it-anyway ()
          :report "Serve the bundle as it stands, and risk a client behind its server."
          (return t))))))
