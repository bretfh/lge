(require :asdf)
(asdf:load-system :lisp-graphics/studio)
(in-package #:lisp-graphics/studio/native)
(destructuring-bind (&optional (version "") (signer "")) (uiop:command-line-arguments)
  (when (equal version "") (error "Give the release a version, such as make studio-release VERSION=1.0"))
  (format t "~&~{~A~%~}" (mapcar #'uiop:native-namestring
                                 (make-release (make-instance 'release :name "lge-studio" :version version :signer signer :executable (truename "output/lisp-distribution/lge-studio-linux-x86_64")
                                                                       :folder (ensure-directories-exist (merge-pathnames "output/lisp-distribution/release/" (uiop:getcwd))))))))
