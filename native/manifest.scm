;; Shared SDL application and editor dependencies. The Lisp launcher selects the implementation.
(add-to-load-path (string-append (dirname (current-filename)) "/../guix"))
(use-modules (gnu packages) (guix profiles) (lge2 profiles))

(define studio-libraries
  (map specification->package
       '("sbcl-alexandria" "sbcl-atomics" "sbcl-babel" "sbcl-bordeaux-threads"
         "sbcl-cffi" "sbcl-cl-ppcre" "sbcl-flexi-streams" "sbcl-fset"
         "sbcl-ironclad" "sbcl-jzon" "sbcl-opticl")))

(concatenate-manifests
 (list (specifications->manifest
        '("sbcl" "sdl3" "pango" "cairo" "glslang" "spirv-cross"
          "vulkan-loader" "font-dejavu"))
       (packages->manifest (asdf-closure studio-libraries))))
