(require :asdf)
(asdf:load-system :arcade)
(lge2/game/serve:start
 'arcade:arcade
 :port (or (ignore-errors (parse-integer (or (uiop:getenv "PORT") "8430"))) 8430))
(loop (sleep 3600))
