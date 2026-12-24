(asdf:load-system :lisp-graphics/browser)
(with-open-file (out "output/miser/schema.h" :direction :output :if-exists :supersede)
  (format out "#define LGE_SCHEMA ~Du~%" (lisp-graphics/wire/frame:schema-hash)))
