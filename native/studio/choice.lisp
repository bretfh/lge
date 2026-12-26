(in-package #:lisp-graphics/studio/native)

(defgeneric page-choice (page)
  (:documentation "References to what is selected on PAGE, the first one first.")
  (:method ((page design-page)) nil))
(defgeneric show-choice (kind designer references)
  (:documentation "Select REFERENCES, whose first is of KIND, on the page that edits them.")
  (:method (kind designer references) (declare (ignore kind designer references)) nil))

(defun same-file-p (designer reference path)
  (uiop:pathname-equal path (merge-pathnames (d:reference-document reference) (designer-directory designer))))

(defun publish-choice (designer)
  (let ((project (designer-project designer)) (choice (page-choice (designer-page designer))))
    (when (and project choice)
      (apply #'studio:select project choice)
      (setf (designer-chosen designer) (nth-value 1 (studio:selection project))))))
(defun follow-choice (designer)
  (let ((project (designer-project designer)))
    (when project
      (let ((references (nth-value 1 (studio:selection project))))
        (unless (eq references (designer-chosen designer))
          (setf (designer-chosen designer) references)
          (when references
            (show-choice (d:reference-kind (first references)) designer references)
            (core:invalidate designer)))))))
