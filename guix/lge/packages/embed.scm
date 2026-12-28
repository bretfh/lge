;;; SPDX-License-Identifier: GPL-3.0-or-later
(define-module (lge packages embed)
  #:use-module (gnu packages)
  #:use-module (guix packages)
  #:use-module (guix git-download)
  #:use-module (guix build-system gnu)
  #:use-module (guix gexp)
  #:use-module ((guix licenses) #:prefix license:)
  #:export (lisp-graphics-source lisp-graphics-embed))

;; Channel modules can be compiled and installed without the repository.
(define lisp-graphics-source
  (origin
    (method git-fetch)
    (uri (git-reference
           (url "https://github.com/bretfh/lge.git")
           (commit "1acc1db007e079c8a824346b266d9a2e51e49ace")))
    (file-name "lisp-graphics-1acc1db-checkout")
    (sha256 (base32 "12m1n1ck663rxg4jbbq16gp8aclg6z40v7irsmr23spd8yv5wdxc"))))

(define-public lisp-graphics-embed
  (package
    (name "lisp-graphics-embed")
    (version (git-version "0.1.0" "1" "1acc1db"))
    (source lisp-graphics-source)
    (build-system gnu-build-system)
    (native-inputs (list (specification->package "pkg-config")))
    (propagated-inputs (map specification->package '("cairo" "sdl3")))
    (arguments
     (list
      #:make-flags #~(list "-C" "src/embed" "CC=gcc" (string-append "PREFIX=" #$output))
      #:phases
      #~(modify-phases %standard-phases
          (delete 'configure)
          (add-after 'install 'install-scene-sources
            (lambda _
              (let ((root (string-append #$output "/share/lisp-graphics/")))
                (for-each (lambda (file) (install-file file (string-append root (dirname file))))
                          (append '("src/core.lisp" "src/paint.lisp" "src/run/fault.lisp" "src/gl/registry.lisp")
                                  (find-files "src/app") (find-files "src/ui")))))))))
    (home-page "https://github.com/bretfh/lge")
    (synopsis "Lisp Graphics scenes and SDL3 support for embedded editors")
    (description "This package provides the portable scene and widget sources,
a C header and a static library for SDL3 windows backed by Cairo.  The caller
owns its main thread and event loop.")
    (license license:gpl3+)))
