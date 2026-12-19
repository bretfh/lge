;; Supplement the engine's existing SBCL environment with the client and
;; its ASDF dependencies. The server is referenced by absolute store path.
(use-modules (guix profiles) (guix packages) (srfi srfi-1)
             (lge2 packages collider))
(packages->manifest
 (cons sbcl-cl-collider-headless
       (filter-map (lambda (row)
                     (let ((p (cadr row)))
                       (and (string-prefix? "sbcl-" (package-name p)) p)))
                   (package-transitive-inputs sbcl-cl-collider-headless))))
