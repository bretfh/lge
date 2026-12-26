(require :asdf)
(asdf:load-system :lisp-graphics/project)
(with-open-file (out "docs/Studio.org" :direction :output :if-exists :supersede :external-format :utf-8) (lisp-graphics/studio/guide:write-manual out))
