(require :asdf)
(asdf:load-system :bounce)
(lge2/game/serve:start 'bounce:bounce :port 8080)
(loop (sleep 3600))
