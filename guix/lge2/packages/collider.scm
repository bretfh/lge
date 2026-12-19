;;; Optional sound design tools for the native editor.
(define-module (lge2 packages collider)
  #:use-module (guix packages)
  #:use-module (guix gexp)
  #:use-module (guix build-system cmake)
  #:use-module (gnu packages audio)
  #:use-module (gnu packages lisp-xyz))

(define-public scsynth-headless
  (package
    (inherit supercollider)
    (name "scsynth-headless")
    (outputs '("out"))
    (build-system cmake-build-system)
    (native-inputs
     (modify-inputs (package-native-inputs supercollider)
       (delete "qttools" "ableton-link")))
    (inputs
     (modify-inputs (package-inputs supercollider)
       (delete "qtdeclarative" "qtsvg" "qtwebchannel" "qtwebsockets"
               "libxt" "readline" "eudev" "avahi" "icu4c" "ruby")))
    (arguments
     (list
      #:configure-flags
      #~(list "-DSYSTEM_BOOST=ON" "-DSYSTEM_YAMLCPP=ON"
              "-DSC_QT=OFF" "-DSC_IDE=OFF" "-DSUPERNOVA=OFF"
              "-DSC_ABLETON_LINK=OFF" "-DSC_HIDAPI=OFF"
              "-DNO_X11=ON" "-DNO_AVAHI=ON" "-DENABLE_TESTSUITE=OFF")
      #:phases
      #~(modify-phases %standard-phases
          (add-after 'unpack 'server-only
            (lambda _
              ;; The top-level file continues with the language, editors,
              ;; classes and examples. We only need the server and UGens.
              (substitute* "CMakeLists.txt"
                (("^add_subdirectory\\(server\\)") "add_subdirectory(server)\nreturn()"))))
          ;; In 3.14.0 a running reverb still needs its plug-in destructor
          ;; when the last graph is freed, even in a non-realtime render.
          (add-after 'unpack 'free-nodes-before-unloading-plugins
            (lambda _
              (substitute* "server/scsynth/SC_World.cpp"
                (("^    if .*unload_plugins.*$") "")
                (("^        deinitialize_library.*$") "")
                (("^        Group_DeleteAll.*" line)
                 (string-append line "    if (unload_plugins) deinitialize_library();\n")))))
          (replace 'check
            (lambda _ (invoke "server/scsynth/scsynth" "-v"))))))
    (synopsis "SuperCollider audio server and synthesis plug-ins")
    (description "This build of SuperCollider provides scsynth and its standard
unit generators for live OSC control and offline rendering without the IDE.")))

(define-public sbcl-cl-collider-headless
  (package
    (inherit sbcl-cl-collider)
    (name "sbcl-cl-collider-headless")
    (inputs
     (modify-inputs (package-inputs sbcl-cl-collider)
       (replace "supercollider" scsynth-headless)
       (delete "jack")))
    (arguments
     (list
      #:asd-systems ''("cl-collider")
      #:phases
      #~(modify-phases %standard-phases
          (add-after 'unpack 'locate-server
            (lambda* (#:key inputs #:allow-other-keys)
              ;; The upstream command is an argv list. Avoid a PATH lookup
              ;; (and any dependency on the external 'which' utility).
              (substitute* "server.lisp"
                (("/usr/local/lib/SuperCollider/plugins")
                 (search-input-directory inputs "/lib/SuperCollider/plugins"))
                ((".*uiop:run-program .*which.*scsynth.*")
                 (string-append "\"" (search-input-file inputs "/bin/scsynth") "\"\n"))))))))
    (synopsis "Common Lisp client for the headless SuperCollider server")))
