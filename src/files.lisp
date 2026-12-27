(defpackage #:lisp-graphics/files
  (:use #:cl)
  (:documentation "Locked, atomic publication for local UTF-8 documents and byte streams.")
  (:export #:octets #:locked #:replace-file #:move #:size #:mode #:set-mode #:make-private #:link-p #:remove-link #:duplicate-descriptor))
(in-package #:lisp-graphics/files)

(defun octets (string)
  "Encode a string as UTF-8 with no byte order mark."
  (babel:string-to-octets string :encoding :utf-8))

(defun checked (answer what)
  (if (minusp answer) (error "Cannot ~A" what) answer))
(defun call-with-descriptor (path fn)
  (let ((fd (checked (cffi:foreign-funcall "open" :string (native path) :int 0 :int) (format nil "open ~A" path))))
    (unwind-protect (funcall fn fd) (cffi:foreign-funcall "close" :int fd :int))))
(defun sync (path)
  "Wait until the file or directory at PATH is on the disk."
  (call-with-descriptor path (lambda (fd) (checked (cffi:foreign-funcall "fsync" :int fd :int) (format nil "flush ~A" path)))))

(defun native (path) (if (stringp path) path (string-right-trim "/" (uiop:native-namestring path))))
(defun move (old new)
  "Rename a file or folder, replacing a file already called NEW."
  (checked (cffi:foreign-funcall "rename" :string (native old) :string (native new) :int) (format nil "rename ~A to ~A" old new)))
(defun attribute (path type linux other)
  "The number of a foreign TYPE that the system records for PATH, at the offset it has on Linux or elsewhere."
  (declare (ignorable linux other))
  (cffi:with-foreign-object (record :uint8 256)
    #+linux (checked (cffi:foreign-funcall "statx" :int -100 :string (native path) :int 0 :uint #x7ff :pointer record :int) (format nil "look at ~A" path))
    #-linux (checked (cffi:foreign-funcall "stat" :string (native path) :pointer record :int) (format nil "look at ~A" path))
    (cffi:mem-ref record type #+linux linux #-linux other)))
(defun mode (path) "The permission bits of the file at PATH." (logand #o777 (attribute path :uint16 28 4)))
(defun size (path) "The number of bytes in the file at PATH, without opening it." (attribute path :uint64 40 96))
(defun set-mode (path mode)
  "Give the file at PATH the permission bits MODE."
  (checked (cffi:foreign-funcall "chmod" :string (native path) :uint32 mode :int) (format nil "set the mode of ~A" path)))
(defun make-private (path) "Let only its owner read and write the file at PATH." (set-mode path #o600))
(defun link-p (path)
  "True when PATH is a symbolic link, broken or not."
  (cffi:with-foreign-object (target :char 1)
    (not (minusp (cffi:foreign-funcall "readlink" :string (native path) :pointer target :size 1 :ssize)))))
(defun remove-link (path)
  "Remove one file, or a link without touching what it leads to."
  (checked (cffi:foreign-funcall "unlink" :string (native path) :int) (format nil "remove ~A" path)))
(defun duplicate-descriptor (from &optional to)
  "Give an open file a second descriptor, TO when supplied, and return it."
  (checked (if to (cffi:foreign-funcall "dup2" :int from :int to :int) (cffi:foreign-funcall "dup" :int from :int)) "copy a file descriptor"))

(defun locked (dir fn)
  "Run FN under an exclusive advisory lock on a local project directory.
Separate file descriptions coordinate independent processes and threads."
  (call-with-descriptor dir
    (lambda (fd)
      (checked (cffi:foreign-funcall "flock" :int fd :int 2 :int) (format nil "lock revision directory ~A" dir))
      (funcall fn))))

(defun replace-file (file bytes &key mode)
  "Flush a sibling temporary file before rename, then flush its directory."
  (let ((dir (uiop:pathname-directory-pathname file)))
    (uiop:with-temporary-file (:stream out :pathname tmp :directory dir :element-type '(unsigned-byte 8))
      (write-sequence bytes out)
      (finish-output out)
      (when mode (set-mode tmp (logand #o777 mode)))
      (sync tmp)
      (move tmp file)
      (sync dir))))
