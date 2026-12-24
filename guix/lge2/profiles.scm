(define-module (lge2 profiles)
  #:use-module (guix packages)
  #:use-module (srfi srfi-1)
  #:export (asdf-inputs asdf-closure))

;; A source registry needs the inputs of each indirect Lisp dependency.
;; Walk both regular and propagated inputs at every level.
(define (input->package x)
  (cond ((package? x) x)
        ((and (pair? x) (package? (cadr x))) (cadr x))
        (else #f)))

(define (asdf-inputs p)
  (filter-map input->package
              (append (package-inputs p) (package-propagated-inputs p))))

(define (asdf-closure seeds)
  (let walk ((todo seeds) (seen '()))
    (cond ((null? todo) seen)
          ((memq (car todo) seen) (walk (cdr todo) seen))
          (else (walk (append (asdf-inputs (car todo)) (cdr todo))
                      (cons (car todo) seen))))))
