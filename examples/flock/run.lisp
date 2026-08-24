(require :asdf)
(asdf:load-system :flock)
(flock:start :port (or (ignore-errors (parse-integer (or (uiop:getenv "PORT") "8090"))) 8090))
(loop (sleep 3600))
