(defpackage #:lge2/serve/batch
  (:use #:cl)
  (:local-nicknames (#:sock #:lge2/serve/socket) (#:echo #:lge2/serve/echo)
                    (#:blob #:lge2/wire/blob) (#:jzon #:com.inuoe.jzon))
  (:documentation "A client's frames for one tick as one binary message.")
  (:export #:send-batch #:*on*))
(in-package #:lge2/serve/batch)

(defvar *on* t)

(defun %blobby-p (frame)
  (and (hash-table-p frame)
       (loop :for v :being :the :hash-values :of frame :thereis (blob:raw-p v))))

(defun %shape (frame)
  (let ((blob:*placing* (make-array 4 :adjustable t :fill-pointer 0)))
    (values (jzon:stringify frame)
            (map 'list #'blob:raw-octets blob:*placing*))))

(defun %pad (n) (logand (+ n 3) (lognot 3)))

(defun %assemble (parts)
  (let* ((at 0)
         (header
           (with-output-to-string (out)
             (write-char #\[ out)
             (loop :for (key shape octets) :in parts
                   :for first := t :then nil
                   :do (unless first (write-char #\, out))
                       (write-string "{\"k\":" out)
                       (write-string (jzon:stringify key) out)
                       (write-string ",\"b\":[" out)
                       (loop :for o :in octets
                             :for first-blob := t :then nil
                             :do (unless first-blob (write-char #\, out))
                                 (format out "~d,~d" at (length o))
                                 (setf at (%pad (+ at (length o)))))
                       (write-string "],\"f\":" out)
                       (write-string shape out)
                       (write-char #\} out))
             (write-char #\] out)))
         (head (sb-ext:string-to-octets header :external-format :utf-8))
         (base (%pad (+ 4 (length head))))
         (out (make-array (+ base at) :element-type '(unsigned-byte 8) :initial-element 0)))
    (setf (aref out 0) (ldb (byte 8 0) (length head))
          (aref out 1) (ldb (byte 8 8) (length head))
          (aref out 2) (ldb (byte 8 16) (length head))
          (aref out 3) (ldb (byte 8 24) (length head)))
    (replace out head :start1 4)
    (let ((cursor base))
      (loop :for (nil nil octets) :in parts
            :do (dolist (o octets)
                  (replace out o :start1 cursor)
                  (setf cursor (+ base (%pad (+ (- cursor base) (length o))))))))
    out))

(defun send-batch (id pairs &key (server sock:*server*) force)
  (lge2/run/trace:span ("send-batch")
    (%send-batch id pairs server force)))

(defun %send-batch (id pairs server force)
  (let ((parts '()))
    (loop :for (key . frame) :in pairs
          :do (if (and *on* key (%blobby-p frame))
                  (multiple-value-bind (shape octets) (%shape frame)
                    (when (echo:sendp id key (cons shape octets) force)
                      (push (list key shape octets) parts)))
                  (sock:send-to id frame :key key :server server :force force)))
    (when parts
      (sock:write-to id (lge2/run/trace:span ("assemble") (%assemble (nreverse parts))) server))))
