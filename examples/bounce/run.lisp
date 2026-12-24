(require :asdf)
(asdf:load-system :bounce)
(lisp-graphics/game/serve:start 'bounce:bounce :port 8080)
(loop (sleep 3600))
