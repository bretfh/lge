(define-module (cef)
  #:use-module (guix packages)
  #:use-module (guix download)
  #:use-module (guix gexp)
  #:use-module (nongnu packages chromium)
  #:export (cef))

(define-public cef
  (package
    (inherit chromium-embedded-framework)
    (name "cef")
    (version "156.0.30")
    (source (origin
              (method url-fetch)
              (uri "https://cef-builds.spotifycdn.com/cef_binary_156.0.30+g6028375+chromium-156.0.8078.96_linux64_minimal.tar.bz2")
              (sha256
               (base32 "04a0y0q8b2njlnxgv7q7p8impyml6989c8lblydsm61ncnfvjv9m"))))
    (arguments
     `(#:patchelf-plan
       `(("Release/libcef.so" ("alsa-lib" "at-spi2-core" "cairo" "cups" "dbus"
                               "expat" "gcc" "glib" "glibc" "gtk+" "libdrm"
                               "libx11" "libxcb" "libxcomposite" "libxdamage"
                               "libxext" "libxfixes" "libxkbcommon" "libxrandr"
                               "libxshmfence" "mesa" "nspr" ("nss" "/lib/nss")
                               "pango"))
         ("Release/libvk_swiftshader.so" ("gcc" "glibc" "libx11" "libxcb")))
       #:install-plan
       `(("Release/" "lib/cef/")
         ("Resources/" "lib/cef/")
         ("include" "include/cef/"))
       #:phases
       (modify-phases %standard-phases
         (delete 'build))))
    (native-inputs '())
    (synopsis "Chromium Embedded Framework, pinned for lge2's desktop window")))
