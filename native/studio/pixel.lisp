(in-package #:lge2/studio/native)

;; These helpers drive Studio's actual offscreen SDL input queue and widgets.
;; No direct workshop edits or external image generation are involved.
(defun pixel-open ()
  "Open the production workshop and select its Pixels tab in Studio's test window."
  (key 26 t)
  (frame) (frame)
  (click 605 174))

(defun pixel-submit (name palette frames fps replace)
  (let* ((items (canvas-list (production-data) "sprites"))
         (before (length items))
         (found (position name items :test #'equal :key #'label-of))
         (text (with-output-to-string (s)
                 (format s "@~A~%!~D~%" name fps)
                 (map nil (lambda (color) (format s "~A " color)) palette)
                 (terpri s)
                 (map nil (lambda (frame)
                            (terpri s)
                            (map nil (lambda (row) (write-line row s)) frame))
                      frames))))
    (assert (if replace found (null found)) () "Check sprite name before pasting ~S" name)
    (click 370 206)
    (frame) (frame)
    (event 5 0 0 0 text)
    (frame)
    (click 252 206)
    (frame)
    (let ((sprites (field (production-data) "sprites")))
      (assert (= (if replace before (1+ before)) (length sprites)) () "Studio did not accept ~S" name)
      (let ((sprite (aref sprites (or found before))))
        (assert (and (equal name (field sprite "name"))
                     (= fps (field sprite "fps"))
                     (equalp (coerce palette 'vector) (field sprite "palette"))
                     (equalp (map 'vector (lambda (frame) (coerce frame 'vector)) frames)
                             (field sprite "frames"))))
        sprite))))

(defun pixel-paste (name palette frames &optional (fps 8))
  "Add a hand-authored sprite using Paste rows. Pass nested lists or vectors."
  (pixel-submit name palette frames fps nil))

(defun pixel-replace (name palette frames &optional (fps 8))
  "Replace an existing sprite by name, preserving stage references."
  (pixel-submit name palette frames fps t))
