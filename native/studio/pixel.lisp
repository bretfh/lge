(in-package #:lisp-graphics/studio/native)

(defun pixel-open () (win:click *editor* "Art") (frame) (win:click *editor* "Pixels") (frame))
(defun pixel-submit (name palette frames fps replace)
  (let* ((items (canvas-list (production-data) "sprites"))
         (found (position name items :test #'equal :key #'label-of))
         (index (or found (length items))))
    (assert (if replace found (null found)) () "Check sprite name before pasting ~S" name)
    (author "sprite" (object "name" name "fps" fps "palette" (coerce palette 'vector)
                             "frames" (map 'vector (lambda (f) (coerce f 'vector)) frames)) index)
    (setf (desk-sprite (desk *editor*)) index)
    (frame)
    (aref (field (production-data) "sprites") index)))

(defun pixel-paste (name palette frames &optional (fps 8))
  "Add a hand-authored sprite through the validated Workshop editor. Pass nested lists or vectors."
  (pixel-submit name palette frames fps nil))

(defun pixel-replace (name palette frames &optional (fps 8))
  "Replace an existing sprite by name, preserving stage references."
  (pixel-submit name palette frames fps t))
