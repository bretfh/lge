(asdf:load-system :lge2/miser)
(defvar *player*
  (lge2/build/miser:play (or (uiop:getenv "GAME") "bounce")
                         :port (parse-integer (or (uiop:getenv "LGE_MISER_PORT") "8520"))))
(format t "~&Close the window with Escape. Stop the server with (lge2/game/serve:stop).~%")
