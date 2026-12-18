(in-package #:lge2/studio/native)

(defvar *console* "")
(defvar *help* #())

(defun act (op &rest fields)
  "Apply a shared Studio edit to the active draft with validation and undo."
  (lge2/studio::command (apply #'object "op" op fields) :render nil))

(defun evaluate-form (text)
  ;; Explicit local console input only. Never read a project field as Lisp.
  (let ((*package* (find-package :lge2/studio/native)) (*read-eval* nil)
        (*print-length* 30) (*print-level* 6) (*print-circle* t))
    (setf *console*
          (with-output-to-string (*standard-output*)
            (let ((*error-output* *standard-output*) (*trace-output* *standard-output*))
              (handler-case
                  (with-input-from-string (in text)
                    (loop with end = (gensym) for form = (read in nil end) until (eq form end)
                          do (dolist (result (multiple-value-list (eval form)))
                               (format t "~&~S~%" result))))
                (error (e) (format t "~&Error ~A" e))))))))

(defun search-help (text)
  (setf *help*
        (coerce (loop for (score name type symbol doc) in (lge2/studio/reference::entries text)
                      repeat 40
                      collect (object "name" name "type" type "doc" doc
                                      "signature" (or (and (symbolp symbol) (fboundp symbol)
                                                           (lge2/studio/reference::signature symbol)) "")))
                'vector)))

(defun mesh-info ()
  (let ((asset (field (lge2/studio/recipes::source) "asset")))
    (when asset
      (let* ((recipe (field asset "recipe")) (id (field recipe "operation"))
             (op (lge2/studio/recipes::lookup id)) (values (field recipe "parameters"))
             (artifact (field asset "artifact"))
             (same (and op (eql (field recipe "version") (field op "version"))
                        (equal (field asset "implementation") (field op "implementation")))))
        (object "operation" id "available" (flag op) "same" (flag same)
                "triangles" (/ (length (field artifact "indices")) 3)
                "uses" (lge2/studio/recipes::uses (or (field (node) "source") (scene-id *work*)))
                "fields" (if same
                             (map 'vector (lambda (spec)
                                            (let ((key (field spec "name")))
                                              (object "key" key "label" (field spec "label")
                                                      "value" (json:stringify (field values key))
                                                      "tip" (format nil "~A to ~A ~A" (field spec "min")
                                                                    (field spec "max") (field spec "unit" "")))))
                                  (field op "fields")) #()))))))
