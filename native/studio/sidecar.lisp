(in-package #:lisp-graphics/studio/native)

(defun default-workshop (path)
  (make-pathname :name (concatenate 'string (pathname-name path) ".workshop") :type "json" :defaults path))

(defun history-file (sidecar)
  (make-pathname :name (concatenate 'string "." (pathname-name sidecar)) :type "recovery" :defaults sidecar))

(defun file-entry (path)
  ;; PROBE-FILE misses dangling symlinks. They still own the destination.
  (handler-case (sb-posix:lstat (namestring path))
    (sb-posix:syscall-error (e)
      (unless (= sb-posix:enoent (sb-posix:syscall-errno e)) (error e)))))

(defun publish-new (path text)
  ;; Hard-link the flushed sibling into an unclaimed name. A racing writer
  ;; wins or loses atomically, never overwrites an existing file.
  (uiop:with-temporary-file (:stream out :pathname tmp :external-format :utf-8
                              :directory (uiop:pathname-directory-pathname path))
    (write-string text out)
    (finish-output out)
    (sb-posix:fsync (sb-sys:fd-stream-fd out))
    (let ((identity (sb-posix:fstat (sb-sys:fd-stream-fd out))))
      (sb-posix:link (namestring tmp) (namestring path))
      identity)))
