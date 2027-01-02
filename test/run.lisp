(require :asdf)
(defpackage #:lisp-graphics/test
  (:use #:cl)
  (:export #:run-tests)
  (:documentation "Run each test in a Lisp and a folder of its own."))
(in-package #:lisp-graphics/test)

(defparameter *suites*
  '(("engine" "nrepl" "protocol" "api" "compatibility" "shared-models" "app" "check" "fixes" "math" "gl" "obj" "registry" "asset" "texture" "font" "keymap" "audio" "uniforms" "skin" "motion"
     "pose" "render" "widget" "page" "lifecycle" "resource" "shared-batch" "socket-pressure" "asset-retirement" "asset-delivered-retirement"
     "session-release" "serve" "echo" "implementation" "style" "native-gpu" "native-ui" "native-api" "canvas" "score" "scene-resources" "frames"
     "app-sdl" "embed" "app-examples" ("app-load" "LGE_FIRST=sdl") ("app-load" "LGE_FIRST=browser") "app-parity" "documentation" "agrees")
    ("browser" "example" "orrery" "relay" "live" "widget-live" "client-live" "app-browser" "page-view" "scene" "studio-page" "studio-live" "headless-lifecycle" "repl")
    ("studio" "editor" "project" "code" "documents" "assets" "builder" "native-studio" "designer" "native-tools" "studio-editors" "studio-drawing" "studio-particles" "studio-team" "studio-resources"
     "studio-mesh" "studio-panels" "extensions" "studio-layout" "studio-scene" "studio-style" "studio-replay" "studio-collider" "studio-takes" "studio-walk" "studio-metal" "studio-mcp" "guide" "drafts" "operations" "revisions"
     "git" "checks" "process" "release" "handoff" "moments" "shape" "consumers" "skills" "export" "packed")))

(defun file (name) (asdf:system-relative-pathname :lisp-graphics name))
(defun run-test (test folder)
  "Run TEST in FOLDER. Return its exit code, what it printed and the seconds it took."
  (destructuring-bind (name &rest environment) (if (consp test) test (list test))
    (ensure-directories-exist folder)
    (let ((start (get-internal-real-time)) (log (merge-pathnames "log.txt" folder)))
      (multiple-value-bind (out problem code)
          (uiop:run-program (append (list "env" "SDL_AUDIO_DRIVER=dummy" "MESA_SHADER_CACHE_DISABLE=true" (format nil "LGE_TEST_DIR=~A" (namestring folder)))
                                    (unless (uiop:getenvp "SDL_VIDEO_DRIVER") (list "SDL_VIDEO_DRIVER=offscreen")) environment
                                    (list #+sbcl (namestring sb-ext:*runtime-pathname*) "--noinform" "--no-userinit" "--no-sysinit" "--non-interactive" "--eval" "(require :asdf)"
                                          "--load" (format nil "test/~A.lisp" name)))
                            :directory (file "") :output log :error-output :output :ignore-error-status t)
        (declare (ignore out problem))
        (when (and (zerop code)
                   (with-open-file (stream log :external-format :latin-1)
                     (loop for line = (read-line stream nil) while line
                           thereis (search "A nested error within --disable-debugger error handling" line))))
          (setf code 1))
        (values code log (round (- (get-internal-real-time) start) internal-time-units-per-second))))))

(defun chosen (names)
  (loop for name in (or (remove "" names :test #'equal) (mapcar #'first *suites*)) for suite = (assoc name *suites* :test #'equal)
        append (if suite (rest suite) (list name))))

(defun run-tests (&rest names)
  "Run the suites and tests in NAMES, or all of them. Return the ones that failed."
  (let ((root (uiop:ensure-directory-pathname (or (uiop:getenvp "LGE_TEST_ROOT") (file (format nil "output/checks/~36R/" (random (expt 36 8) (make-random-state t))))))) (failed nil))
    (loop for test in (chosen names) for i from 1 for name = (if (consp test) (format nil "~{~A~^ ~}" test) test)
          for folder = (merge-pathnames (format nil "~D-~A/" i (if (consp test) (first test) test)) root)
          do (multiple-value-bind (code log seconds) (run-test test folder)
               (cond ((zerop code) (format t "~&PASS ~A, ~D s~%" name seconds))
                     (t (push name failed)
                        (format t "~&~A~&FAIL ~A, exit ~D, ~D s~%" (uiop:read-file-string log) name code seconds)))
               (finish-output)))
    (unless (uiop:getenvp "LGE_TEST_ROOT") (uiop:delete-directory-tree root :validate t :if-does-not-exist :ignore))
    (format t "~&~:[Every test passed~;Failed: ~:*~{~A~^, ~}~]~%" (reverse failed))
    (reverse failed)))
