(require :asdf)
(asdf:load-system :lisp-graphics/scene)
(asdf:load-system :lisp-graphics/audio)
(load "examples/courtyard/application.lisp")

(defpackage #:lisp-graphics/test/app-load
  (:use #:cl)
  (:local-nicknames (#:app #:lisp-graphics/app) (#:r #:lisp-graphics/render)
                    (#:sound #:lisp-graphics/audio/sound) (#:bulk #:lisp-graphics/gl/bulk)))
(in-package #:lisp-graphics/test/app-load)

(defun check-delivery (name bytes)
  (let* ((url (first (sound:urls (sound:named name))))
         (reply (uiop:symbol-call :lisp-graphics/serve/asset :route nil url)))
    (assert (= 200 (first reply)))
    (assert (equalp bytes (third reply)))))

(defun exports ()
  (sort (loop for s being each external-symbol in :lisp-graphics/app collect (symbol-name s)) #'string<))

(let* ((native-first (equal "sdl" (uiop:getenv "LGE_FIRST")))
       (octets (make-array 70300 :element-type '(unsigned-byte 8) :initial-element 97))
       (host (app:run #'courtyard:make-courtyard))
       (exports (exports)) (draws (r:draws host)))
  (unwind-protect
       (progn
         (assert (not (or (find-package :lisp-graphics/serve/socket) (find-package :lisp-graphics/sdl))))
         (sound:sound "before" :clips (list octets))
         (assert (null (first (sound:urls (sound:named "before")))))
         (if native-first
             (app:run #'courtyard:make-courtyard :backend :sdl :frames 2
               :capture (lambda (window)
                          (when (zerop (app:sample window))
                            (asdf:load-system :lisp-graphics/app-browser))
                          (assert (null bulk:*ship*))
                          (assert (equalp draws (r:draws window)))))
             (let ((server (app:run #'courtyard:make-courtyard :backend :browser
                                    :port (+ 21200 (random 200)) :clock (constantly 0))))
               (unwind-protect
                    (progn
                      (assert (null (find-package :lisp-graphics/sdl)))
                      (asdf:load-system :lisp-graphics/app-sdl)
                      (assert (equalp draws (r:draws server)))
                      (let ((done (sb-thread:make-semaphore)))
                        (app:post server (lambda () (sb-thread:signal-semaphore done)))
                        (assert (sb-thread:wait-on-semaphore done :timeout 5))))
                 (app:stop server))))
         (sound:sound "after" :clips (list octets))
         (check-delivery "before" octets)
         (check-delivery "after" octets)
         (app:drive host :seconds 1/60)
         (app:with-session (host) (assert (null bulk:*ship*)))
         (assert (= 1 (app:tick host)))
         (assert (equal exports (exports)))
         (assert (equalp draws (r:draws host)))
         (format t "~&PASS ~A loaded first, active hosts, public API and exact asset bytes~%"
                 (if native-first "SDL" "browser")))
    (app:stop host)))

(let ((seen nil))
  (labels ((visit (name)
             (unless (member name seen :test #'equal)
               (push name seen)
               (dolist (each (asdf:system-depends-on (asdf:find-system name)))
                 (let ((each (if (listp each) (car (last each)) each)))
                   (assert (not (uiop:string-prefix-p "sb-" each)) () "~A needs ~A, which Miser does not have" name each)
                   (when (uiop:string-prefix-p "lisp-graphics" each) (visit each)))))))
    (visit "lisp-graphics/app-sdl") (visit "lisp-graphics/canvas")))
(format t "~&PASS a program needs nothing that only SBCL has~%")
