(define-module (lge2 packages lge2)
  #:use-module (guix packages)
  #:use-module (guix gexp)
  #:use-module (guix build-system asdf)
  #:use-module ((guix licenses) #:prefix license:)
  #:use-module (gnu packages lisp-xyz)
  #:use-module (lge2 packages sento)
  #:export (sbcl-lisp-graphics))

(define %checkout
  (dirname (dirname (dirname (dirname
   (canonicalize-path (or (current-filename) (search-path %load-path "lge2/packages/lge2.scm"))))))))

(define-public sbcl-lisp-graphics
  (package
    (name "sbcl-lisp-graphics")
    (version "0.1.0")
    (source (local-file %checkout "lisp-graphics" #:recursive? #t
                        #:select? (lambda (file stat)
                                    (let ((b (basename file)))
                                      (not (or (member b '(".git" "output"))
                                               (string-prefix? ".#" b)))))))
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
