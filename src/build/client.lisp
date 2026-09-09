(defpackage #:lge2/build/client
  (:use #:cl)
  (:local-nicknames (#:fault #:lge2/run/fault))
  (:documentation "What the browser gets, and whether what it got is current.

*CLIENT-FILES* is the authority on which sources the cross-compiler reads, and
therefore on which sources are bound by what JSCL can compile rather than by
what SBCL can. test/check.lisp reads this list to know which files to hold to
the shorter rules; nothing guesses from a directory name.

The order is a load order. A file naming another file's package must come after
the file that defines it, and JSCL will not tell you which one you got wrong.")
  (:export #:*client-files* #:*root* #:root #:client-file #:output-path
           #:stale-sources #:assert-current))
(in-package #:lge2/build/client)

(defvar *root* (asdf:system-source-directory :lge2)
  "The tree the client is built from: the system's own directory, taken when this
file loads so a saved image keeps it. A game sets it to its own.")

(defvar *client-files*
  '("src/shared/scalar"
    "src/shared/rnd"
    "src/shared/math"
    "src/shared/look"
    "src/wire/frame"
    "src/wire/handshake"
    "src/wire/probe"
    "src/wire/shaders"
    "src/wire/scene"
    "src/wire/mesh"
    "src/wire/render"
    "src/wire/view"
    "src/wire/pose"
    "src/client/js"
    "src/client/loading"
    "src/client/asset"
    "src/client/net"
    "src/client/probe"
    "src/client/gl"
    "src/client/sprite"
    "src/client/state"
    "src/client/mesh"
    "src/wire/texture"
    "src/client/texture"
    "src/client/skin"
    "src/client/target"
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
    "src/client/input"
    "src/client/bind"
    "src/client/render"
    "src/client/readback"
    "src/client/run"
    "src/wire/repl"
    "src/client/slynk")
  "In load order, relative to *ROOT*, without the type.")

(defun root () *root*)

(defun client-file (name)
  (merge-pathnames (concatenate 'string name ".lisp") (root)))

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
        (mapcar #'client-file *client-files*)
        (remove-if-not (lambda (f)
                         (let ((w (and (probe-file f) (file-write-date f))))
                           (and w (> w built))))
                       (mapcar #'client-file *client-files*)))))

(defun assert-current ()
  (let ((stale (stale-sources)))
    (when stale
      (error "static/client.js was built before ~{~a~^, ~}. The compiled client ~
              and the server have to come from the same sources."
             (mapcar #'file-namestring stale)))))
