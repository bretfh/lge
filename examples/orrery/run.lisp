(require :asdf)
(asdf:load-system :orrery)
(lge2/game/serve:start
 'orrery:orrery
 :port (or (ignore-errors (parse-integer (or (uiop:getenv "PORT") "8420"))) 8420))
(loop (sleep 3600))
