(defpackage #:lge2/studio/build
  (:use #:cl)
  (:local-nicknames (#:client #:lge2/build/client) (#:jscl #:lge2/build/jscl))
  (:export #:ensure-browser #:bundle))
(in-package #:lge2/studio/build)

(defparameter *root* (asdf:system-relative-pathname :lge2 "output/studio-client/")
  "Resolve once when loading Studio. Concurrent requests for the runtime
and editor must not ask ASDF to reload a changed system definition.")

(defun bundle (name)
  "Resolve a generated Studio browser asset relative to the editor build directory."
  (merge-pathnames name *root*))

(defun ensure-browser ()
  "Keep the editor separate from the client shipped with a scene."
  (let* ((client:*root* *root*)
         (files (list (client:client-file "src/studio/browser")))
         (out (client:output-path)))
    (when (or (not (probe-file out)) (not (probe-file (bundle "static/jscl.js")))
              (some (lambda (file) (> (file-write-date file) (file-write-date out))) files))
      (jscl:compile-client :files files))))
