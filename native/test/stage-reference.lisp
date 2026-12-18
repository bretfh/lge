(asdf:load-system :stage)
(load "native/stage-view.lisp")
(in-package #:stage)

;; Sample the engine itself, independently of the exported tracks, on both
;; sides of the loop seam and with the same menu and camera changes as play.
(with-open-file (out "output/miser/test/stage-reference.sexp"
                     :direction :output :if-exists :supersede)
  (game:setup (make-instance 'stage))
  (let ((*print-pretty* nil) (*print-length* nil) (*print-level* nil))
    (dotimes (i 125)
      (case i
        (61 (%turn "swing"))
        (70 (%turn "orbit"))
        (77 (fly :closer))
        (80 (fly :higher))
        (85 (look 135))
        (116 (%turn "orbit"))
        (121 (%turn "swing")))
      (multiple-value-bind (camera projection) (view-matrices)
        (print (concatenate 'list camera projection
                            (skin:palette (skin:clip-named "wave") *clock*)) out))
      (incf *clock* (/ 1.0 *rate*)))))
