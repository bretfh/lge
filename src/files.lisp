(defpackage #:lisp-graphics/files
  (:use #:cl)
  (:documentation "Locked, atomic publication for local UTF-8 documents and byte streams.")
  (:export #:octets #:locked #:replace-file))
(in-package #:lisp-graphics/files)

(defun octets (string)
  "Encode a string as UTF-8 with no byte order mark."
  (sb-ext:string-to-octets string :external-format :utf-8))

(defun locked (dir fn)
  "Run FN under an exclusive advisory lock on a local project directory.
Separate file descriptions coordinate independent processes and threads."
  (let ((fd (sb-posix:open (namestring dir) sb-posix:o-rdonly 0)))
    (unwind-protect
         (progn
           (unless (zerop (cffi:foreign-funcall "flock" :int fd :int 2 :int))
             (error "Cannot lock revision directory ~A" dir))
           (funcall fn))
      (sb-posix:close fd))))

(defun sync-directory (dir)
  (let ((fd (sb-posix:open (namestring dir) sb-posix:o-rdonly 0)))
    (unwind-protect (sb-posix:fsync fd) (sb-posix:close fd))))

(defun replace-file (file bytes &key mode)
  "Flush a sibling temporary file before rename, then flush its directory."
  (let ((dir (uiop:pathname-directory-pathname file)))
    (uiop:with-temporary-file (:stream out :pathname tmp :directory dir :element-type '(unsigned-byte 8))
      (write-sequence bytes out)
      (finish-output out)
      (when mode (sb-posix:fchmod (sb-sys:fd-stream-fd out) (logand #o777 mode)))
      (sb-posix:fsync (sb-sys:fd-stream-fd out))
      (sb-posix:rename (namestring tmp) (namestring file))
      (sync-directory dir))))
