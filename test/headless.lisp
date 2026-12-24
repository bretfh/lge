(defpackage #:lisp-graphics/test/headless
  (:use #:cl)
  (:export #:start #:stop #:*graphics-flags*))
(in-package #:lisp-graphics/test/headless)

(defun debugger-up-p (port)
  (zerop (nth-value 2
           (uiop:run-program
            (list "curl" "-s" "--max-time" "1"
                  (format nil "http://127.0.0.1:~d/json/version" port))
            :output nil :error-output nil :ignore-error-status t))))

(defvar *graphics-flags* '("--use-angle=swiftshader" "--enable-unsafe-swiftshader"))

(defun start (url port &key profile
                         (flags (list* "--mute-audio" "--disable-audio-output" *graphics-flags*)))
  "Start an owned Chrome. An explicit PROFILE belongs to the caller and survives STOP."
  (when (debugger-up-p port)
    (error "Refusing to attach to an existing browser on port ~D" port))
  (when (some (lambda (flag)
                (or (uiop:string-prefix-p "--user-data-dir" flag)
                    (uiop:string-prefix-p "--disk-cache-dir" flag)))
              flags)
    (error "Pass a persistent profile with :profile, not Chrome flags"))
  (uiop:launch-program
   (append
    (list "bash" (namestring (asdf:system-relative-pathname :lisp-graphics "test/headless.sh"))
          (if profile (namestring profile) "")
          (or (uiop:getenv "CHROME") "google-chrome")
          "--headless=new" "--no-sandbox" "--window-size=1280,720"
          (format nil "--remote-debugging-port=~d" port))
    flags (list url))
   :input :stream :output nil :error-output :interactive))

(defun stop (process port)
  (when process
    (let ((input (uiop:process-info-input process)))
      (when (and input (open-stream-p input)) (close input)))
    (unless (zerop (uiop:wait-process process))
      (error "Headless browser supervisor failed on port ~D" port))
    (when port
      (loop repeat 30 until (not (debugger-up-p port)) do (sleep .1)
            finally (when (debugger-up-p port)
                      (error "Chrome debugger still active on port ~D" port))))))
