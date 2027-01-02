(require :asdf)
(asdf:load-system :lisp-graphics/studio)
(defpackage #:lge-api-baseline
  (:use #:cl)
  (:local-nicknames (#:help #:lisp-graphics/help) (#:core #:lisp-graphics/studio/core)))
(in-package #:lge-api-baseline)

(defun parameter-text (form)
  (let ((*print-pretty* nil) (*print-case* :downcase) (*print-gensym* nil))
    (prin1-to-string form)))

(defun call-contract (name)
  (let* ((record (help:lookup name))
         (full (gethash "name" record))
         (colon (position #\: full)))
    (unless (and (equal "available" (gethash "status" record))
                 (equal "stable" (gethash "stability" record))
                 (plusp (length (gethash "doc" record))))
      (error "No documented stable export for ~A" name))
    (let* ((*package* (find-package (string-upcase (subseq full 0 colon))))
           (symbol (find-symbol (string-upcase (subseq full (1+ colon)))))
           (args (lisp-graphics/introspection:lambda-list symbol))
           (keys (position '&key args)))
      (list name (gethash "system" record) (gethash "kind" record)
            (parameter-text (subseq args 0 keys))
            (when keys (mapcar #'parameter-text (subseq args (1+ keys))))))))

(defun operation-contract (entry)
  (append (loop for field in '("id" "version" "effect" "target") collect (gethash field entry))
          (list (loop for input across (gethash "inputs" entry)
                      collect (loop for field in '("name" "type" "required") collect (gethash field input)))
                (lisp-graphics/studio/objects:content-id entry))))

(defun snapshot ()
  (list (mapcar #'call-contract (help:stable-calls))
        (map 'list #'operation-contract (core:operations))))

(defun write-snapshot (file)
  "Write a candidate for review to a new file. Never refresh a baseline in place."
  (let ((sections (snapshot)))
    (with-open-file (out file :direction :output :if-exists :error)
      (let ((*print-pretty* nil))
        (write-line "(" out)
        (dolist (section sections)
          (write-line " (" out)
          (dolist (entry section) (format out "  ~S~%" entry))
          (write-line " )" out))
        (write-line ")" out)))))

(defun compatible-call-p (old new)
  (and (equal (subseq old 0 4) (subseq new 0 4))
       (subsetp (fifth old) (fifth new) :test #'equal)))

(defun compatible-operation-p (old new)
  "Old recorded requests require the same description fingerprint as the live registry."
  (equal old new))

(defun check-sections (sections)
  (unless (and (= (length sections) 2)
               (loop for section in sections for width in '(5 6)
                     always (and (consp section)
                                 (every (lambda (row) (and (= (length row) width) (stringp (first row)))) section)
                                 (= (length section) (length (remove-duplicates section :key #'first :test #'equal))))))
    (error "Expected two nonempty sections with distinct API names and operation IDs."))
  sections)

(defun verify (file)
  "Check saved calls and operations against this image. Report all incompatible entries."
  (let ((errors nil) (now (check-sections (snapshot))) (saved (check-sections (uiop:safe-read-file-form file))))
    (loop for before in saved for today in now
          for check in (list #'compatible-call-p #'compatible-operation-p) do
            (dolist (old before)
              (let ((new (assoc (first old) today :test #'equal)))
                (unless (and new (funcall check old new))
                  (push (format nil "Expected ~S~%Found ~S" old new) errors)))))
    (when errors (error "API regressions in ~A~%~{~A~%~}" file errors))
    (format t "~&PASS ~D calls and ~D operations checked against ~A~%" (length (first saved)) (length (second saved)) file)))
