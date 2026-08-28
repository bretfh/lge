(require :asdf)
(asdf:load-system :bounce)

(defpackage #:lge2/test/example
  (:use #:cl)
  (:local-nicknames (#:d #:lge2/data)
                    (#:frame #:lge2/wire/frame)
                    (#:fault #:lge2/run/fault)
                    (#:program #:lge2/gl/program)
                    (#:sock #:lge2/serve/socket)
                    (#:jzon #:com.inuoe.jzon)
                    (#:wsd #:websocket-driver)))
(in-package #:lge2/test/example)

(defvar *checks* 0)
(defvar *failures* 0)
(defparameter +port+ (+ 8300 (random 900))
  "A fresh port each run. Two of these racing on a fixed port is a failure that
looks like a broken handshake and is not one.")
(defparameter +patience+ 4.0)

(defun fail (fmt &rest args)
  (incf *failures*)
  (format *error-output* "~&FAIL  ~?~%" fmt args))

(defmacro check (name form)
  `(progn (incf *checks*)
          (handler-case (unless ,form (fail "~a" ,name))
            (error (e) (fail "~a~%      ~a" ,name e)))))

(defun play (&key (seconds 1.0) (say nil) (drawing t))
  "Connect as a well-behaved client, answer the handshake, and collect every
frame the game sends for SECONDS. SAY is sent once the scene has started.

DRAWING is what a browser says when it has actually put a frame on screen, and a
harness pretending to be one has to say it too. BROADCAST waits for it, because
hello only means the two images agree and is sent before a program is compiled or
a mesh uploaded. Passing NIL is how the check below proves the gate is a gate."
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
                     (when drawing
                       (wsd:send client
                                 (jzon:stringify (frame:build "ready" :frames 1)))))
                   (when (and say (string= "scene" type))
                     (let ((once say))
                       (setf say nil)
                       (wsd:send client once)))))
               "a frame the harness was reading")))
    (wsd:start-connection client)
    (sleep seconds)
    (handler-case (wsd:close-connection client) (error () nil))
    (reverse (d:held got))))

(defun of-type (frames type)
  (find type frames :key #'frame:frame-type :test #'string=))

(defun all-of-type (frames type)
  (remove-if-not (lambda (f) (string= type (frame:frame-type f))) frames))

(defun report-and-exit ()
  (format t "~&~d checks, ~d failures~%" *checks* *failures*)
  (sb-ext:exit :code (if (plusp *failures*) 1 0)))

(lge2/game/serve:start 'bounce:bounce :port +port+ :count 6)
(sleep 0.6)

(unwind-protect
     (progn

(check "the game declared a program and the client is told its source"
       (let* ((frames (play :seconds 0.8))
              (shaders (of-type frames "shaders"))
              (programs (and shaders (frame:read-of "shaders" "programs" shaders))))
         (and programs
              (= 1 (length programs))
              (string= "body" (gethash "name" (aref programs 0)))
              (search "a_color" (gethash "vertex" (aref programs 0)))
              (search "#version 300 es" (gethash "fragment" (aref programs 0)))
              (search "v_color" (gethash "fragment" (aref programs 0))))))

(check "the version line is the first thing in the shader and not a comment"
       (let ((source (program:vertex (program:named "body"))))
         (zerop (search "#version 300 es" source))))

(check "the client is told how big the world is and what draws it"
       (let* ((frames (play :seconds 0.8))
              (config (of-type frames "config")))
         (and config
              (eql bounce:*width* (frame:read-of "config" "width" config))
              (string= "body" (frame:read-of "config" "program" config)))))

(check "the scene arrives, repeatedly, and carries every body"
       (let* ((frames (play :seconds 1.0))
              (scenes (all-of-type frames "scene")))
         (and (> (length scenes) 20)
              (= 6 (frame:read-of "scene" "count" (first scenes))))))

(check "the clock in the scene actually advances"
       (let* ((scenes (all-of-type (play :seconds 1.0) "scene"))
              (first-time (frame:read-of "scene" "time" (first scenes)))
              (last-time (frame:read-of "scene" "time" (car (last scenes)))))
         (> last-time first-time)))

(check "the bodies move"
       (let* ((scenes (all-of-type (play :seconds 0.8) "scene"))
              (a (frame:read-of "scene" "packed" (first scenes)))
              (b (frame:read-of "scene" "packed" (car (last scenes)))))
         (not (string= a b))))

(check "a body stays inside the world it is bouncing in"
       (progn (sleep 1.0)
              (every (lambda (b)
                       (and (<= 0.0 (bounce::body-x b) bounce:*width*)
                            (<= 0.0 (bounce::body-y b) bounce:*height*)))
                     (bounce:bodies))))

(check "a click makes a body, and the tick is what makes it"
       (let ((before (length (bounce:bodies))))
         (play :seconds 0.8
               :say (jzon:stringify
                     (frame:build "act" :name "pointer" :down t :x 100.0 :y 100.0)))
         (= (1+ before) (length (bounce:bodies)))))

(check "a key the game does not know is not an error"
       (let ((before (length (bounce:bodies))))
         (play :seconds 0.6
               :say (jzon:stringify
                     (frame:build "act" :name "KeyQ" :down t :x 0.0 :y 0.0)))
         (= before (length (bounce:bodies)))))

(check "a shader can be replaced while it is running"
       (let ((was (program:fragment (program:named "body"))))
         (let ((bounce:*fragment* "
in vec3 v_color;
uniform float u_time;
out vec4 frag;
void main() { frag = vec4(v_color.bgr, 1.0); }
"))
           (bounce:reshade)
           (let ((now (program:fragment (program:named "body"))))
             (and (not (string= was now))
                  (search "v_color.bgr" now)
                  (zerop (search "#version 300 es" now)))))))

(check "the tick keeps up with the rate it was asked for"
       (let* ((scenes (all-of-type (play :seconds 1.0) "scene"))
              (span (- (frame:read-of "scene" "time" (car (last scenes)))
                       (frame:read-of "scene" "time" (first scenes)))))
         (and (> (length scenes) 30) (< 0.5 span 1.5))))

(check "a client that has not drawn is greeted in full and ticked at not at all"
       (let ((quiet (all-of-type (play :seconds 1.0 :drawing nil) "scene"))
             (busy (all-of-type (play :seconds 1.0) "scene")))
         (and (= 1 (length quiet))
              (> (length busy) 30))))

       nil)
  (lge2/game/serve:stop))

(report-and-exit)
