;;; Run test/native-window.lisp on an X server of its own. Run it with
;;; guix shell xorg-server xdotool -- make test SUITE=native-x11
(require :asdf)
(let* ((server (uiop:launch-program '("Xvfb" "-nolisten" "tcp" "-screen" "0" "1280x800x24" "-displayfd" "1") :output :stream))
       (display (format nil ":~A" (read-line (uiop:process-info-output server)))))
  (unwind-protect
       (uiop:run-program (list "env" (format nil "DISPLAY=~A" display) (format nil "LGE_TEST_DISPLAY=~A" display) "SDL_VIDEO_DRIVER=x11"
                               (format nil "LGE_XDOTOOL=~A" (uiop:run-program '("sh" "-c" "command -v xdotool") :output '(:string :stripped t)))
                               "./lge" "lisp" "--script" "test/native-window.lisp")
                         :output :interactive :error-output :interactive)
    (uiop:terminate-process server) (uiop:wait-process server)))
