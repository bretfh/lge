(defpackage #:lge2/build/miser
  (:use #:cl)
  (:import-from #:lge2/build/export #:export-game)
  (:documentation "SBCL entry points for the native Linux player. The browser
compiler and the running game remain independent of the native toolchain.")
  (:export #:build #:launch #:play #:export-game))
(in-package #:lge2/build/miser)

(defun root ()
  (asdf:system-source-directory :lge2))

(defun make-path-argument (variable path)
  "Pass a literal path to Make by doubling each dollar sign."
  (with-output-to-string (out)
    (format out "~A:=" variable)
    (loop for c across (namestring (truename path))
          do (when (char= c #\$) (write-char c out))
             (write-char c out))))

(defun gpu-client-p ()
  (equal "1" (uiop:getenv "LGE_SDL_GPU")))

(defun build (&key offline project rig (game (if project :scene :bounce)) directory)
  "Build the shared live client, or a standalone GAME with OFFLINE.
PROJECT names a saved Studio JSON file and implies OFFLINE. In that case
GAME names the output and defaults to SCENE. Supply RIG for an animated GLB."
  (when (and rig (not project)) (error "RIG requires a saved Studio project"))
  (when (and project directory) (error "Choose either a Studio project or a game directory"))
  (let ((name (string-downcase game)))
    (unless (and (plusp (length name)) (alpha-char-p (char name 0))
                 (every (lambda (c) (or (alphanumericp c) (find c "-_"))) name))
      (error "Invalid game name ~S" name))
    (uiop:run-program (append (list "make" (cond ((or offline project) "miser-package")
                                               ((gpu-client-p) "miser-gpu")
                                               (t "miser"))
                                    (concatenate 'string "GAME=" name))
                              (when rig (list (make-path-argument "LGE_RIG" rig)))
                              (cond (project (list (make-path-argument "PROJECT" project)))
                                    (directory (list (make-path-argument "GAME_DIR" directory)))))
                      :directory (root) :output :interactive :error-output :interactive)))

(defun launch (profile &key (port 8520) test)
  "Connect a new native window to an existing local game server. PROFILE
selects the bounce, orrery or stage client behavior. Return a process handle."
  (check-type port (integer 1 65535))
  (let ((name (string-downcase profile)))
    (unless (member name '("bounce" "orrery" "stage") :test #'equal)
      (error "Unknown Miser player profile ~s" name))
    (unless (probe-file (merge-pathnames (if (gpu-client-p) "output/miser/client-gpu"
                                           "output/miser/client")
                                         (root)))
      (error "Build the client with (lge2/build/miser:build) first."))
    (uiop:launch-program (append (list "native/run" (write-to-string port) name)
                                 (when test '("--test")))
                           :directory (root) :output :interactive :error-output :interactive)))

(defun play (example &key (port 8520) test)
  "Start an example in this SBCL image and launch its native window. The
server stays available for live edits until LGE2/GAME/SERVE:STOP. TEST
enables the private integration input script in a fresh test image."
  (check-type port (integer 1 65535))
  (when (lge2/game/serve:current)
    (error "A game is running. Use LAUNCH to connect or stop the game first."))
  (let* ((name (string-downcase example))
         (system (cond ((equal name "bounce") :bounce)
                       ((equal name "orrery") :orrery)
                       ((equal name "stage") :stage)
                       (t (error "Expected bounce, orrery or stage, got ~s." example)))))
    (asdf:load-system system)
    (when (eq system :stage)
      (load (merge-pathnames "native/stage-view.lisp" (root))))
    (when test
      (load (merge-pathnames (format nil "native/test/~a.lisp" name) (root))))
    (let ((class (find-symbol (symbol-name system) system)))
      (lge2/game/serve:start class :port port :address "127.0.0.1" :check-client nil)
      (handler-case (launch name :port port :test test)
        (error (e) (lge2/game/serve:stop) (error e))))))
