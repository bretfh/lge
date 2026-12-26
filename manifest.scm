;;; What the engine needs: sbcl-lisp-graphics's inputs, walked, since guix does not
;;; propagate asdf inputs and clack alone pulls in most of a hundred packages.

(use-modules (guix profiles) (gnu packages))
(add-to-load-path (string-append (dirname (current-filename)) "/guix"))
(use-modules (lge2 profiles) (lge2 packages lge2) (lge2 packages jscl))

(concatenate-manifests
 (list (specifications->manifest (list "sbcl" "node" "sdl3" "pango" "cairo" "font-dejavu"))
       (packages->manifest (cons jscl (asdf-closure (asdf-inputs sbcl-lisp-graphics))))))
