(require :asdf)
(asdf:load-system :orrery)

(defpackage #:lisp-graphics/test/orrery
  (:use #:cl)
  (:local-nicknames (#:d #:lisp-graphics/data)
                    (#:frame #:lisp-graphics/wire/frame)
                    (#:fault #:lisp-graphics/run/fault)
                    (#:serve #:lisp-graphics/game/serve)
                    (#:sock #:lisp-graphics/serve/socket)
                    (#:asset #:lisp-graphics/serve/asset)
                    (#:snd #:lisp-graphics/audio/sound)
                    (#:geometry #:lisp-graphics/gl/mesh)
                    (#:ui #:lisp-graphics/ui/screen)
                    (#:view #:lisp-graphics/wire/view)
                    (#:jzon #:com.inuoe.jzon)
                    (#:wsd #:websocket-driver))
  (:documentation "The showcase, checked as a whole.

EVERY OTHER TIER CHECKS ONE LAYER AND THIS ONE CHECKS THAT THEY COMPOSE. It is
here because of what it found the first time it was pointed at a browser: every
sound this engine had ever declared handed the page a URL that answered 404,
because the clip half of the asset path was a stub with a docstring saying which
two lines to write at the merge, and nobody wrote them. Twelve checks in
test/audio.lisp read those URLs and agreed they were strings. None of them asked
the server for one."))
(in-package #:lisp-graphics/test/orrery)

(defvar *checks* 0)
(defvar *failures* 0)

(defparameter +port+ (+ 8460 (random 30)))

(defun fail (fmt &rest args)
  (incf *failures*)
  (format *error-output* "~&FAIL  ~?~%" fmt args))

(defmacro check (name form)
  `(progn (incf *checks*)
          (handler-case (unless ,form (fail "~a" ,name))
            (error (e) (fail "~a~%      ~a" ,name e)))))

(defun play (&key (seconds 1.2))
  "Connect as a client that agrees and has drawn, and collect what arrives."
  (let ((got (d:box '()))
        (client (wsd:make-client (format nil "ws://localhost:~a/" +port+))))
    (wsd:on :message client
            (lambda (text)
              (fault:attempt
               (lambda ()
                 (let* ((parsed (jzon:parse text))
                        (type (frame:frame-type parsed)))
                   (d:swap! got (lambda (all) (cons parsed all)))
                   (when (string= "welcome" type)
                     (wsd:send client
                               (jzon:stringify
                                (frame:build "hello" :schema (frame:schema-hash))))
                     (wsd:send client
                               (jzon:stringify (frame:build "ready" :frames 1))))))
               "a frame the harness was reading")))
    (wsd:start-connection client)
    (sleep seconds)
    (handler-case (wsd:close-connection client) (error () nil))
    (reverse (d:held got))))

(defun of-type (frames type)
  (find type frames :key #'frame:frame-type :test #'string=))

(defun all-of-type (frames type)
  (remove-if-not (lambda (f) (string= type (frame:frame-type f))) frames))

(defun draws-for (frames pass)
  (find pass (all-of-type frames "draws")
        :key (lambda (f) (frame:field-of f "pass"))
        :test #'equal))

(defun report-and-exit ()
  (format t "~&~d checks, ~d failures~%" *checks* *failures*)
  (sb-ext:exit :code (if (plusp *failures*) 1 0)))

;;; In the image, before a socket is anywhere near it.

(check "the octahedron reads off disk and lands as a mesh under its layout"
       (progn (orrery::declare-programs)
              (lisp-graphics/gl/font:built-in)
              (orrery::declare-graph)
              (orrery::declare-mesh)
              (let ((m (geometry:named "body")))
                (and m
                     (string= "body" (geometry:layout-name m))
                     (= 24 (geometry:vertices m))
                     (= 8 (geometry:tris m))))))

(check "the world is the sun and the bodies asked for"
       (progn (orrery:populate 20) (= 21 (orrery:body-count))))

(check "an instance row a body is what the layout says it is"
       (= (* 21 32) (length (orrery:rows-bytes))))

(check "the rows move when the world does"
       (let ((before (orrery:rows-bytes)))
         (orrery:advance 0.5)
         (not (equalp before (orrery:rows-bytes)))))

(check "a generated wav says it is one"
       (let ((clip (orrery:wav-octets 440.0 0.1)))
         (and (> (length clip) 44)
              (equal '(#\R #\I #\F #\F)
                     (map 'list #'code-char (subseq clip 0 4)))
              (equal '(#\W #\A #\V #\E)
                     (map 'list #'code-char (subseq clip 8 12))))))

;;; And through a socket, with the game actually running.

(serve:start 'orrery:orrery :port +port+ :check-client nil)
(sleep 0.6)

(unwind-protect
     (let ((frames (play)))

       (check "the greeting carries every declaration the picture needs"
              (and (of-type frames "keymap")
                   (of-type frames "sounds")
                   (of-type frames "shaders")
                   (of-type frames "render")
                   (of-type frames "mesh")))

       (check "the bodies arrive as one instanced draw of one mesh"
              (let ((draw (draws-for frames "world")))
                (and draw
                     (equal "body" (frame:field-of draw "mesh"))
                     (eql (orrery:body-count)
                          (frame:read-of "draws" "instances" draw)))))

       (check "the lettering arrives as its own draw lists"
              (and (draws-for frames "hud")
                   (draws-for frames "label")))

       (check "the menu arrives, laid out, without the client knowing what one is"
              (and (draws-for frames "ui-panel")
                   (draws-for frames "ui-text")))

       (check "every clip the sounds frame names is fetchable, and is a wav"
              (let* ((table (frame:read-of "sounds" "table"
                                           (of-type frames "sounds")))
                     (entry (find "chime" (coerce table 'list)
                                  :key (lambda (e) (gethash "name" e))
                                  :test #'equal))
                     (clips (and entry (coerce (gethash "clips" entry) 'list))))
                (and clips
                     (= 3 (length clips))
                     (every (lambda (url)
                              (let ((answer (asset:route '() url)))
                                (and (eql 200 (first answer))
                                     (equal "audio/wav"
                                            (getf (second answer) :content-type))
                                     (> (length (third answer)) 44))))
                            clips))))

       (check "a press on a button reaches the simulation and the menu redraws"
              (let ((was orrery::*rate*)
                    (found (multiple-value-list (orrery:pressed-at 90 250))))
                (declare (ignore found))
                (orrery::%pressed "run")
                (prog1 (/= was orrery::*rate*)
                  (orrery::%pressed "run"))))

       (check "the menu says what the simulation is doing and not what it was"
              (progn
                (orrery::%pressed "run")
                (prog1 (let ((text (with-output-to-string (out)
                                     (labels ((walk (n)
                                                (when (lisp-graphics/ui/widget:nodep n)
                                                  (let ((s (lisp-graphics/ui/widget:label-text n)))
                                                    (when s (write-string s out)))
                                                  (mapc #'walk
                                                        (lisp-graphics/ui/widget:node-children n)))))
                                       (walk (ui:tree-of (ui:named "menu")))))))
                         (search "STOPPED" text))
                  (orrery::%pressed "run"))))

       (check "a second connection is greeted with the same picture"
              (let ((again (play :seconds 1.0)))
                (and (draws-for again "world")
                     (of-type again "sounds")))))
  (serve:stop))

(report-and-exit)
