(asdf:load-system :lisp-graphics/miser)
(defvar *player*
  (lisp-graphics/build/miser:play (or (uiop:getenv "GAME") "bounce")
                         :port (parse-integer (or (uiop:getenv "LGE_MISER_PORT") "8520"))))
(format t "~&Close the window with Escape. Stop the server with (lisp-graphics/game/serve:stop).~%")
