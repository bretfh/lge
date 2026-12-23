(define-module (lge2 packages lge2)
  #:use-module (guix packages)
  #:use-module (guix gexp)
  #:use-module (guix build-system asdf)
  #:use-module ((guix licenses) #:prefix license:)
  #:use-module (gnu packages lisp-xyz)
  #:use-module (lge2 packages sento)
  #:export (sbcl-lge2))

(define %checkout
  (dirname (dirname (dirname (dirname
   (canonicalize-path (or (current-filename) (search-path %load-path "lge2/packages/lge2.scm"))))))))

(define-public sbcl-lge2
  (package
    (name "sbcl-lge2")
    (version "0.0.1")
    (source (local-file %checkout "lge2" #:recursive? #t
                        #:select? (lambda (file stat)
                                    (let ((b (basename file)))
                                      (not (or (member b '(".git" "output"))
                                               (string-prefix? ".#" b)))))))
    (build-system asdf-build-system/sbcl)
    (arguments (list #:tests? #f #:asd-systems ''("lge2")))
    (inputs (list sbcl-alexandria sbcl-atomics sbcl-bordeaux-threads sbcl-clack sbcl-jzon
                  sbcl-fset sbcl-flexi-streams sbcl-hunchentoot sbcl-lack sbcl-lass
                  sbcl-opticl sbcl-sento sbcl-spinneret sbcl-usocket sbcl-websocket-driver))
    (home-page "https://github.com/bretfh/lge")
    (synopsis "Lisp game engine")
    (description "A game engine: an SBCL server, a JSCL browser client and
WebGL2.")
    (license license:gpl3+)))
