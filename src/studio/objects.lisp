(defpackage #:lisp-graphics/studio/objects
  (:use #:cl #:lisp-graphics/scene/document)
  (:import-from #:lisp-graphics/files #:octets #:locked #:replace-file)
  (:local-nicknames (#:json #:com.inuoe.jzon))
  (:documentation "Canonical JSON, immutable SHA-256 objects and atomic local file updates.")
  (:export #:content-id #:encode #:put-object #:get-object #:put-bytes #:get-bytes
           #:stage-project #:read-project #:locked #:replace-file #:octets #:*stage-hook*))
(in-package #:lisp-graphics/studio/objects)

(defvar *stage-hook* nil "Test hook called at storage boundaries for deterministic fault injection.")

(defun encode (value)
  "Return Studio canonical JSON v1. Object keys sort by character code,
array order is significant, and JZON writes round-trippable JSON scalars."
  (with-output-to-string (out)
    (labels ((emit (x)
               (cond
                 ((hash-table-p x)
                  (write-char #\{ out)
                  (loop for k in (sort (loop for k being the hash-keys of x collect k) #'string<)
                        for i from 0 do
                          (unless (stringp k) (error "Expected a JSON string key"))
                          (unless (zerop i) (write-char #\, out))
                          (write-string (json:stringify k) out)
                          (write-char #\: out)
                          (emit (field x k)))
                  (write-char #\} out))
                 ((and (vectorp x) (not (stringp x)))
                  (write-char #\[ out)
                  (loop for v across x for i from 0 do
                    (unless (zerop i) (write-char #\, out)) (emit v))
                  (write-char #\] out))
                 (t (write-string (json:stringify x) out)))))
      (emit value))))

(defun digest (bytes)
  (ironclad:byte-array-to-hex-string (ironclad:digest-sequence :sha256 bytes)))

(defun content-id (value)
  "Identify a JSON value by SHA-256 of its canonical UTF-8 bytes."
  (digest (octets (encode value))))

(defun blob (dir key)
  (unless (and (stringp key) (= (length key) 64)
               (every (lambda (c) (find c "0123456789abcdef")) key))
    (error "Invalid Studio object handle ~S" key))
  (merge-pathnames (concatenate 'string "objects/" key) dir))

(defun get-bytes (dir key &key expected-size)
  "Read and verify an immutable object. Only a lowercase SHA-256 ID is valid."
  (with-open-file (in (blob dir key) :element-type '(unsigned-byte 8))
    (let* ((size (file-length in))
           (bytes (progn
                    (when (and expected-size (/= size expected-size))
                      (error "Unexpected size for Studio object ~A" key))
                    (make-array size :element-type '(unsigned-byte 8)))))
      (unless (and (= (length bytes) (read-sequence bytes in)) (equal key (digest bytes)))
        (error "Damaged Studio object ~A" key))
      bytes)))

(defun put-bytes (dir bytes)
  "Store an octet vector once, verify the stored bytes and return its handle."
  (let* ((key (digest bytes)) (file (blob dir key)))
    (unless (probe-file file) (replace-file file bytes))
    (get-bytes dir key)
    key))

(defun put-object (dir value)
  "Store canonical JSON as an immutable object and return its handle."
  (put-bytes dir (octets (encode value))))

(defun get-object (dir key)
  "Decode a verified immutable Studio JSON object."
  (let ((text (sb-ext:octets-to-string (get-bytes dir key) :external-format :utf-8)))
    (json:parse text :max-string-length (max 1 (length text)))))

(defvar *staged* (make-hash-table :test 'eq #+sbcl :weakness #+sbcl :key #+sbcl :synchronized #+sbcl t))
(defun put-asset (dir asset)
  (let ((known (gethash asset *staged*)))
    (if (and (equal dir (car known)) (probe-file (blob dir (cdr known)))) (cdr known)
        (let ((id (put-object dir asset))) (setf (gethash asset *staged*) (cons dir id)) id))))

(defun stage-project (dir project)
  "Store each baked asset and scene separately. Return the root object ID.
The v1 project and its extension fields remain unchanged."
  (let ((doc (alexandria:copy-hash-table project)))
    (setf (gethash "scenes" doc)
          (map 'vector
               (lambda (scene)
                 (let ((scene (alexandria:copy-hash-table scene)))
                   (setf (gethash "nodes" scene)
                         (map 'vector (lambda (node)
                                        (let ((asset (field node "asset")))
                                          (if (null asset) node
                                              (let ((node (alexandria:copy-hash-table node)))
                                                (setf (gethash "asset" node) (put-asset dir asset))
                                                node))))
                              (field scene "nodes")))
                   (prog1 (put-object dir scene)
                     (when *stage-hook* (funcall *stage-hook* :scene)))))
               (field project "scenes")))
    (put-object dir (object "format" 1 "document" doc "content" (content-id project)))))

(defun read-project (dir key)
  "Reassemble a detached v1 document and verify its complete content ID.
Validation of registered kinds is separate so unknown extensions survive."
  (let* ((root (get-object dir key)) (doc (field root "document")))
    (unless (eql 1 (field root "format")) (error "Unsupported Studio root"))
    (setf (gethash "scenes" doc)
          (map 'vector
               (lambda (id)
                 (let ((scene (get-object dir id)))
                   (loop for n across (field scene "nodes") for asset = (field n "asset")
                         when asset do (setf (gethash "asset" n) (get-object dir asset)))
                   scene))
               (field doc "scenes")))
    (unless (equal (field root "content") (content-id doc)) (error "Inconsistent Studio project root"))
    doc))
