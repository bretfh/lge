(define-module (lge2 packages lge2)
  #:use-module (guix packages)
  #:use-module (guix gexp)
  #:use-module (guix build-system asdf)
  #:use-module ((guix licenses) #:prefix license:)
  #:use-module (gnu packages lisp-xyz)
  #:use-module (lge2 packages embed)
  #:use-module (lge2 packages sento)
  #:use-module (gnu packages)
  #:export (sbcl-lisp-graphics sbcl-lisp-graphics-sdl))

(define-public sbcl-lisp-graphics
  (package
    (name "sbcl-lisp-graphics")
    (version "0.1.0")
    (source lisp-graphics-source)
    (build-system asdf-build-system/sbcl)
    (arguments (list #:tests? #f #:asd-systems ''("lisp-graphics")))
    (inputs (list sbcl-alexandria sbcl-atomics sbcl-bordeaux-threads sbcl-clack sbcl-jzon
                  sbcl-fset sbcl-flexi-streams sbcl-hunchentoot sbcl-lack sbcl-lass
                  sbcl-opticl sbcl-sento sbcl-spinneret sbcl-usocket sbcl-websocket-driver))
    (home-page "https://github.com/bretfh/lge")
    (synopsis "Lisp Graphics Environment")
    (description "Common Lisp toolkit for composing interactive scenes,
building interfaces and simulating games.  The base system runs headlessly.")
    (license license:gpl3+)))

(define-public sbcl-lisp-graphics-sdl
  (package
    (inherit sbcl-lisp-graphics)
    (name "sbcl-lisp-graphics-sdl")
    (arguments
     (list #:tests? #f #:asd-systems ''("lisp-graphics" "lisp-graphics/app-sdl")
           #:phases
           #~(modify-phases %standard-phases
               (add-after 'unpack 'resolve-native-libraries
                 (lambda* (#:key inputs #:allow-other-keys)
                   (substitute* '("native/application/sdl.lisp" "native/application/paint.lisp")
                     (("lib(SDL3|cairo|pangocairo-1.0)\\.so\\.[02]" lib)
                      (search-input-file inputs (string-append "/lib/" lib)))))))))
    (inputs (append (map specification->package '("sdl3" "cairo" "pango" "sbcl-babel"
                                                 "sbcl-cffi" "sbcl-ironclad" "sbcl-cl-ppcre"))
                    (map cadr (package-inputs sbcl-lisp-graphics))))
    (synopsis "Lisp Graphics Environment with SDL3 application support")
    (description "Run Lisp Graphics scenes in an SDL3 window using the
lisp-graphics/app-sdl ASDF system.  The package includes the headless systems.")))
