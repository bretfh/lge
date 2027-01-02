;;; Make the archive people download, from the Studio that studio-package.lisp left in output/release.
(require :asdf)
(asdf:load-system :lisp-graphics/studio)
(in-package #:lisp-graphics/studio/app)
(destructuring-bind (&optional (version "") (signer "") (destination "output/release/")) (uiop:command-line-arguments)
  (when (equal version "") (error "Give the release a version, such as tools/workflow release 1.0"))
  (let ((folder (merge-pathnames (uiop:ensure-directory-pathname destination) (uiop:getcwd))))
    (packaging:seal folder)
    (format t "~&~{~A~%~}" (mapcar #'uiop:native-namestring
                                   (make-release (make-instance 'release :name "lge-studio" :version version :signer signer :folder folder
                                                                         :inventory (merge-pathnames "components.txt" folder)
                                                                         :executable (or (packaging:program-in folder "LGE Studio") (packaging:program-in folder "lge-studio"))))))))
