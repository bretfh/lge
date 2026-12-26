;;; What the engine and Studio need: sbcl-lisp-graphics's inputs, walked, since guix does not
;;; propagate asdf inputs and clack alone pulls in most of a hundred packages.

(use-modules (guix profiles) (gnu packages))
(add-to-load-path (string-append (dirname (current-filename)) "/guix"))
(use-modules (lge2 profiles) (lge2 packages lge2) (lge2 packages jscl) (lge2 packages collider))

(concatenate-manifests
 (list (specifications->manifest
        '("sbcl" "node" "sdl3" "pango" "cairo" "font-dejavu" "glslang" "spirv-cross"
          "vulkan-loader" "libsoup" "patchelf"))
       (packages->manifest (cons jscl (asdf-closure (cons sbcl-cl-collider-headless (asdf-inputs sbcl-lisp-graphics)))))))
