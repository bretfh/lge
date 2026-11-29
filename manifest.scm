;;; What the engine needs: sbcl-lge2's inputs, walked, since guix does not
;;; propagate asdf inputs and clack alone pulls in most of a hundred packages.

(use-modules (guix profiles) (guix packages) (gnu packages) (srfi srfi-1))
(add-to-load-path (string-append (dirname (current-filename)) "/guix"))
(use-modules (lge2 packages lge2) (lge2 packages jscl))

(define (input->package x)
  (cond ((package? x) x)
        ((and (pair? x) (package? (cadr x))) (cadr x))
        (else #f)))

(define (dependencies p)
  (filter-map input->package
              (append (package-inputs p) (package-propagated-inputs p))))

(define (closure seeds)
  (let walk ((todo seeds) (seen '()))
    (cond ((null? todo) seen)
          ((memq (car todo) seen) (walk (cdr todo) seen))
          (else (walk (append (dependencies (car todo)) (cdr todo))
                      (cons (car todo) seen))))))

(concatenate-manifests
 (list (specifications->manifest (list "sbcl" "node"))
       (packages->manifest (cons jscl (closure (dependencies sbcl-lge2))))))
