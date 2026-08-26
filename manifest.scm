;;; What the engine needs.
;;;
;;; A package goes in here when a file actually requires one, not before, and
;;; sbcl-opticl is the one exception. It is in ahead of src/gl/texture.lisp,
;;; which does not exist yet: the texture layer decodes PNG on the server and
;;; opticl is what it will decode with. Nothing in src/ names it today.
;;;
;;; There is still no database and no audio codec in this list, because nothing
;;; names one and nothing is about to.
;;;
;;; guix does not propagate asdf inputs, so the closure is walked here rather
;;; than listed: clack alone pulls in most of a hundred packages.

(use-modules (guix profiles) (guix packages) (gnu packages) (srfi srfi-1))
(add-to-load-path (string-append (dirname (current-filename)) "/guix"))
(use-modules (sento) (timer-wheel) (local-time-duration) (pure-tls)
             (cl-cancel) (precise-time) (jscl))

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

(define lisp-systems
  (cons sbcl-sento
        (map specification->package
             (list "sbcl-alexandria"
                   "sbcl-bordeaux-threads"
                   "sbcl-clack"
                   "sbcl-fset"
                   "sbcl-hunchentoot"
                   "sbcl-jzon"
                   "sbcl-lack"
                   "sbcl-lass"
                   "sbcl-opticl"
                   "sbcl-spinneret"
                   "sbcl-usocket"
                   "sbcl-websocket-driver"))))

(concatenate-manifests
 (list (specifications->manifest (list "sbcl" "node"))
       (packages->manifest (cons jscl (closure lisp-systems)))))
