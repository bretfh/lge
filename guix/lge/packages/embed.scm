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
           (commit "37f49146c108e31c59265b35d553c168c0b2e9ec")))
    (file-name "lisp-graphics-37f4914-checkout")
    (sha256 (base32 "0x20kngsjl89gjh9syzzi5yxwzkhii7km3xahvbv099dl6y7dn8c"))))

(define-public lisp-graphics-embed
  (package
    (name "lisp-graphics-embed")
    (version (git-version "0.1.0" "1" "37f4914"))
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
