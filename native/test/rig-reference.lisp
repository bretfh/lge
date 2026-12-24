(asdf:load-system :lisp-graphics/scene)
(in-package #:lisp-graphics/scene/rig)

(defun wire-values (raw)
  (let ((bytes (lisp-graphics/wire/blob:raw-octets raw)))
    (sb-sys:with-pinned-objects (bytes)
      (loop for i below (length bytes) by 4
            collect (sb-sys:sap-ref-single (sb-sys:vector-sap bytes) i)))))

(load-rig (uiop:getenv "LGE_RIG"))
(let* ((world (instantiate (load-project "output/miser/test/rig-project.json")))
       (game (make-instance 'scene-game :world world))
       (actors (figures world))
       (joints (length (field (rig-info) "joints"))))
  (assert (= 2 (length actors)))
  ;; Prove the fixture would detect an exporter that ignores pose keys.
  (dolist (a actors)
    (let ((corrected (copy-seq (figure-palette a world))))
      (assert (some (lambda (x y) (> (abs (- x y)) .01))
                    corrected (figure-palette a world t)))))
  (with-open-file (out "output/miser/test/rig-reference.sexp"
                       :direction :output :if-exists :supersede)
    (let ((*print-pretty* nil) (*print-length* nil) (*print-level* nil))
      (dotimes (i 181)
        (when (zerop (mod i 3))
          (loop for a in actors for slot in *slots* do
            (print (wire-values (lisp-graphics/wire/frame:field-of (figure-frame game a slot) "data")) out)
            (print (coerce (pose:pack-palette (figure-palette a world) joints) 'list) out)))
        (advance world (/ 1.0 60))))))
