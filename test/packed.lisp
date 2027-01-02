(require :asdf)
(asdf:load-system :lisp-graphics/window)
(asdf:load-system :lisp-graphics/packaging)
(defpackage #:lisp-graphics/test/packed (:use #:cl) (:local-nicknames (#:p #:lisp-graphics/paint)))
(in-package #:lisp-graphics/test/packed)

(defun put (path &rest lines)
  (with-open-file (out (ensure-directories-exist path) :direction :output) (format out "~{~A~%~}" lines)))

(uiop:with-temporary-file (:pathname mark)
  (let* ((dir (uiop:ensure-directory-pathname (format nil "~A-packed" (namestring mark)))) (source (merge-pathnames "poster/" dir)) (out (merge-pathnames "out/" dir))
         (engine (namestring (asdf:system-source-directory :lisp-graphics))) (surface (p:make 8 8)))
    (unwind-protect
         (progn
           (let ((app (merge-pathnames "My App.app/Contents/MacOS/My App" dir)))
             (assert (null (lisp-graphics/packaging:program-in dir "My App")))
             (put app "fixture")
             (assert (equal (truename app) (lisp-graphics/packaging:program-in dir "My App"))))
           (put (merge-pathnames "poster.asd" source) "(asdf:defsystem #:poster :depends-on (#:lisp-graphics/ui #:lisp-graphics/canvas #:lisp-graphics/app) :components ((:file \"poster\")))")
           (put (merge-pathnames "poster.lisp" source)
                "(defpackage #:poster (:use #:cl) (:local-nicknames (#:ui #:lisp-graphics/ui) (#:canvas #:lisp-graphics/canvas) (#:resource #:lisp-graphics/resource)) (:export #:start))"
                "(in-package #:poster)"
                "(resource:register :paper \"paper.png\" :system \"poster\")"
                "(defclass poster (ui:component) ())"
                "(defun paint () (canvas:image :paper 0 0 :width 64 :height 64) (canvas:box 4 4 8 8 #xffffff))"
                "(defmethod ui:view ((self poster)) (ui:row (list (ui:image :paper :width 64 :height 64) (ui:surface 'paint :columns 64 :rows 64))))"
                "#+sbcl (defclass form-view (ui:component) ())"
                "#+sbcl (defmethod ui:view ((self form-view)) (ui:row (list (ui:button \"Add\" :id \"add\" :on-activate :add) (ui:text-field \"\" :id \"name\" :on-commit :name))))"
                "#+sbcl (defun first-view ()"
                "  (let ((start (lisp-graphics/implementation:get-bytes-consed)))"
                "    (ui:with-view (host (make-instance 'form-view)) (assert (ui:bounds host \"name\")))"
                "    (let ((bytes (- (lisp-graphics/implementation:get-bytes-consed) start)))"
                "      (format t \"~&First view allocated ~D bytes~%\" bytes)"
                "      (assert (< bytes (* 8 1024 1024))))))"
                "(defun start () #+sbcl (first-view) (format t \"~&paper ~A~%\" (resource:revision :paper)) (lisp-graphics/app:run (lambda () (make-instance 'poster)) :backend :sdl :title \"Poster\"))")
           (p:clear surface) (p:rect surface 0 0 8 8 #xcc3344) (p:png (p:pixels surface) 8 8 (merge-pathnames "paper.png" source))
           (put (merge-pathnames "system.sexp" out)
                (with-standard-io-syntax (setf *print-readably* nil)
                  (prin1-to-string (list :file (namestring (merge-pathnames "poster.asd" source)) :system "poster" :entry "poster:start"
                                         :directories (list* (namestring source) engine
                                                             (loop for place in (uiop:split-string (or (uiop:getenv "CL_SOURCE_REGISTRY") "") :separator ":")
                                                                   when (uiop:directory-exists-p place) collect place))))))
           (lisp-graphics/packaging:bake out "poster")
           (uiop:delete-directory-tree source :validate t)
           (multiple-value-bind (said error-output status)
               (uiop:run-program (list "env" "SDL_VIDEO_DRIVER=offscreen" "SDL_AUDIO_DRIVER=dummy" (format nil "XDG_CACHE_HOME=~Acache" (namestring dir))
                                       (namestring (merge-pathnames "poster" out)) "--self-test")
                                 :output :string :error-output :output :ignore-error-status t)
             (declare (ignore error-output))
             (assert (and (zerop status) (search "PASS standalone application" said)) () "~A" said)
             (assert (= 8 (p:picture-size (first (directory (merge-pathnames "cache/lge/resources/packed/*.png" dir)))))))
           (format t "~&PASS a standalone application holds its own artwork~%"))
      (p:dispose surface)
      (uiop:delete-directory-tree dir :validate t :if-does-not-exist :ignore))))
