(in-package #:lisp-graphics/studio/native)

(defun active-buffer (&optional (app *editor*))
  "Return the visible editable Lisp buffer or NIL. Use on Studio's event thread."
  (let* ((desk (desk app)) (page (desk-code desk)))
    (when (and page (not (code-page-readonly page))
               (ui:bounds app "code-editor"))
      (code-page-buffer page))))
