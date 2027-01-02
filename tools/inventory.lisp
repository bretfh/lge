(defpackage #:lge-inventory (:use #:cl) (:export #:write-inventory))
(in-package #:lge-inventory)

(defun components ()
  "Snapshot only the declared metadata of loaded systems, before ASDF clears them."
  (loop for name in (asdf:already-loaded-systems)
        for system = (asdf:registered-system name)
        when system collect (list name (asdf:component-version system) (asdf:system-licence system))))

(defparameter *engine* (components))

(defun value (text)
  (if (and (stringp text) (plusp (length text))
           (not (find-if (lambda (ch) (< (char-code ch) 32)) text))
           (not (uiop:absolute-pathname-p text)))
      text "unreported"))

(defun write-inventory (file)
  "Record ASDF metadata for the image builder and its project. Missing fields stay visible."
  (with-open-file (out (ensure-directories-exist file) :direction :output :if-exists :supersede :external-format :utf-8)
    (format out "Image built with ~A ~A~%Loaded ASDF systems | version | declared license~%"
            (lisp-implementation-type) (lisp-implementation-version))
    (loop for (name version license) in (sort (remove-duplicates (append *engine* (components)) :from-end t :key #'first :test #'equal)
                                             #'string< :key #'first)
          do (format out "~A | ~A | ~A~%" (value name) (value version) (value license)))
    (format out "~%This build inventory can include build tools. Review runtime, native libraries,~%assets, license texts, notices and source obligations before distribution.~%")))
