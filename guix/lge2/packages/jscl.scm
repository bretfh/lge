(define-module (lge2 packages jscl)
  #:use-module (guix packages)
  #:use-module (guix git-download)
  #:use-module (guix build-system copy)
  #:use-module (guix gexp)
  #:use-module ((guix licenses) #:prefix license:)
  #:export (jscl))

(define-public jscl
  (package
    (name "jscl")
    (version "0.8.2")
    (source (origin
              (method git-fetch)
              (uri (git-reference
                    (url "https://github.com/jscl-project/jscl")
                    (commit "896f66eb75ae004ec5b21a3d6587a9171475f4ac")))
              (file-name (git-file-name name version))
              (sha256
               (base32 "077ssgpppsjqwr8wf4y0hwna2h9p8zksarb46f457wi2m62q74kf"))))
    (build-system copy-build-system)
    (arguments
     (list #:install-plan
           ''(("jscl.lisp"    "share/jscl/")
              ("package.json" "share/jscl/")
              ("src"          "share/jscl/src")
              ("node"         "share/jscl/node")
              ("tests.lisp"   "share/jscl/"))
           #:phases
           #~(modify-phases %standard-phases
               ;; GET-CURRENT-GIT-COMMIT shells out to git against its own
               ;; source directory. There is no .git in the store, so it
               ;; aborts the bootstrap. Return the packaged commit instead.
               (add-before 'install 'unhitch-from-git
                 (lambda _
                   (substitute* "jscl.lisp"
                     (("\\(uiop:run-program `\\(\"git\" \"-C\" ,\\*base-directory\\*")
                      (string-append
                       "\"896f66eb75ae004ec5b21a3d6587a9171475f4ac\" #+(or) "
                       "(uiop:run-program `(\"git\" \"-C\" ,*base-directory*"))))))))
    (home-page "https://github.com/jscl-project/jscl")
    (synopsis "Common Lisp to JavaScript compiler")
    (description "JSCL compiles a subset of Common Lisp to JavaScript.  It is
loaded into a host Lisp, which then bootstraps a jscl.js runtime and can
compile application sources to standalone JavaScript.")
    (license license:gpl3+)))

jscl
