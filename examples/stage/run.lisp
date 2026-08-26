(require :asdf)
(asdf:load-system :stage)
(stage:start :port (or (ignore-errors (parse-integer (or (uiop:getenv "PORT") "8317"))) 8317))
(loop (sleep 3600))
