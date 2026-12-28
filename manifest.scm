;;; What LGE needs from the system while it is worked on. Its Lisp libraries come from ocicl.csv.

(use-modules (guix profiles) (gnu packages))
(add-to-load-path (string-append (dirname (current-filename)) "/guix"))
(use-modules (lge2 packages jscl) (lge2 packages collider))

(concatenate-manifests
 (list (specifications->manifest
        '("sbcl" "node" "sdl3" "pango" "cairo" "font-dejavu" "glslang" "spirv-cross"
          "vulkan-loader" "libsoup" "openssl" "patch" "patchelf"))
       (packages->manifest (list jscl scsynth-headless))))
