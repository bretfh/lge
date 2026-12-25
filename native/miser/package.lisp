;;; Assemble a saved Common Lisp world with the matching unmodified VM image
;;; format (Miser src/vm/image.c). Only the ELF interpreter and run path differ.
(require :sb-posix)
(defpackage #:lisp-graphics/packaging
  (:use #:cl)
  (:export #:runtimes #:deliver))
(in-package #:lisp-graphics/packaging)
(defun read-bytes (file)
  (with-open-file (in file :element-type (quote (unsigned-byte 8)))
    (let ((bytes (make-array (file-length in) :element-type (quote (unsigned-byte 8)))))
      (assert (= (length bytes) (read-sequence bytes in)))
      bytes)))
(defun runtimes (&optional portable-only)
  (loop for suffix in (if portable-only '("linux-x86_64") '("guix" "linux-x86_64"))
        collect (cons suffix (read-bytes
                              (format nil "output/lisp-distribution/kit/vm-~A" suffix)))))
(defun deliver (world runtimes stem)
  "Attach WORLD to each runtime. Never overwrite an existing export."
  (let ((image (read-bytes world)))
    (loop for (suffix . vm) in runtimes
          for path = (format nil "~A-~A" stem suffix) do
      (with-open-file (out path :direction :output :element-type '(unsigned-byte 8)
                               :if-exists :error)
        (write-sequence vm out)
        (loop repeat (mod (- (length vm)) 65536) do (write-byte 0 out))
        (write-sequence image out)
        (map nil (lambda (c) (write-byte (char-code c) out)) "MISERPRG")
        (dotimes (i 8) (write-byte (ldb (byte 8 (* i 8)) (length image)) out))
        (finish-output out)
        (sb-posix:fchmod (sb-sys:fd-stream-fd out) #o755))
      (format t "~&Built ~A~%" path))))
