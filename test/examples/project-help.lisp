(asdf:load-system :lisp-graphics/help)
(defpackage #:lantern
  (:use #:cl)
  (:local-nicknames (#:help #:lisp-graphics/help))
  (:export #:ignite))
(in-package #:lantern)

(defun ignite (fuel)
  "Light the lamp if FUEL is positive."
  (plusp fuel))

(let ((book (help:make-catalog :lantern "lantern")))
  (help:add-task book "Light the lamp" 'ignite :example "(lantern:ignite 2)" :topics "fuel")
  (help:add-task book "Light a lamp" 'ignite :example "(lantern:ignite 3)" :topics "fuel")
  (assert (equal (help:tasks :catalog book :query "lamp fuel") '(("Light a lamp" "lantern:ignite"))))
  (let ((info (help:lookup "lantern:ignite" :catalog book)))
    (assert (equal (gethash "doc" info) (documentation 'ignite 'function)))
    (assert (equal (gethash "example" info) "(lantern:ignite 3)"))
    (assert (equal "unsupported" (gethash "status" (help:lookup "ui:button" :catalog book))))
    (assert (null (ignore-errors (help:add-task book "Private" 'ignite-private))))
    (gethash "status" info)))
