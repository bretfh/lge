(require :asdf)
(asdf:load-system :flock)
(lge2/game/serve:start
 'flock:flock
 :port (or (ignore-errors (parse-integer (or (uiop:getenv "PORT") "8090"))) 8090))
(loop (sleep 3600))
