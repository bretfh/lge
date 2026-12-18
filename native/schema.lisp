(asdf:load-system :lge2)
(with-open-file (out "output/miser/schema.h" :direction :output :if-exists :supersede)
  (format out "#define LGE_SCHEMA ~Du~%" (lge2/wire/frame:schema-hash)))
